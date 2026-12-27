{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module Main (main) where

import qualified OpenGirl.Env
import qualified Codec.Picture as Picture   -- mapTileSuite
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (Exception, SomeException, bracket, evaluate, finally, throwIO, try)
import Control.Monad (filterM, forM, forM_, replicateM, unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit, isSpace, toLower, toUpper)
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.IORef
import Data.List (foldl', group, intercalate, isInfixOf, isPrefixOf, isSuffixOf, mapAccumL, nub, sort, stripPrefix, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word32, Word64)
import Data.Int (Int32, Int64)
import GHC.Float (castWord32ToFloat)
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)  -- [ELLIE-AUTH r6] a fresh probe stamp for the header row
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getCurrentDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , setCurrentDirectory
  , withCurrentDirectory
  )
import System.Environment (getArgs, getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..), exitFailure, exitSuccess)
import System.FilePath ((</>), makeRelative, takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode(WriteMode), hClose, openTempFile, withBinaryFile)
import qualified System.IO as StdIO (hSetEncoding, stderr, stdout, utf8)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (deserialize)
import NoUpload (faultsIn, plantedUploads, uploadFaults)

import LLCommon.UUID (LLUUID(..), uuidToString, uuidFromString)
import GHC.Conc (atomically, readTVar, readTVarIO, writeTVar)
import LLMessage.RegionHandle (gridToRegionHandle)
import LLMessage.ZeroCoding (setZeroCodingFlag, zeroCodeDecode, zeroCodeEncode)
import qualified Viewer.ChildRegionState as CRS  -- [SEED404] C2 tp_dest_retire
import Viewer.CommandSurface
import Viewer.Ellie
import Viewer.Ellie.CliOAuth
import Viewer.Ellie.Config
import Viewer.Ellie.OpenAI
import Viewer.Ellie.Outbound (sealOutbound)
import Viewer.Ellie.Types
import Viewer.HttpThrottle (newHttpThrottle)
import Viewer.GLTFMaterialCache (exactIndex, gmeNormalTex, parseGLTFJSON)   -- indexNumberSuite
import Viewer.AnimationCache (animCacheBooks, animCacheCensus, lookupAnimation, markReady, newAnimCacheWith, requestAnimation, retireAnimCacheAssets)
import Viewer.AnimDecode (AnimAsset(..), JointAnim(..), RotKey(..))
import Linear (Quaternion(..), V3(..))
import Viewer.SmallFileWriter (PendingRead(NotPending), swPending)
import qualified Viewer.TextureCache as TexC
import Viewer.GUI.AreaSearch (newAreaSearchState)
import Viewer.GUI.AvatarEditor (newAvatarEditorState, renderAvatarEditor)
import Renderer.FFI (rendererIsImGuiEnabled, rendererSetEnginePanelVisible)
import Viewer.Frame.HudDraws (freeHudDraws, hudDrawsPtr, hudDrawsRoom, newHudDraws, putHudDraw)
import qualified Renderer.Types as RT
import Viewer.UIFFI (getInputBuf, getWorkAreaTop, setInputBuf)
import Viewer.Win32 (workFractionRect, getForegroundWindow)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.GUI.WorldMap as WM   -- G5: the map's search timeout + canvas
import qualified Viewer.ScriptPrompts as ScriptPrompts

import qualified Viewer.MapTile as MapTile
import qualified Control.Exception as MapEx (uninterruptibleMask_)
import qualified Data.Vector.Storable as StorableVec
import Viewer.GUI.PanelState
  ( DockLayout(..)
  , gcParticipantIds
  , guiAddChat
  , guiChatNews
  , guiOpenGroupIMSession
  , guiOpenIMSession
  , newGUIState
  , DockSlot(..)
  , FriendInfo(..)
  , PanelPlacementRequest(..)
  , ChatMessage(cmFrom, cmMessage)
  , guiAddChat, guiAddIMMessage, guiAddGroupIMMessage   -- chatLinksSuite
  , GUIState(..)
  , ToastNotification(..)
  , GroupInfo(..)
  , IMMessage(..)
  , IMSession(..)
  , InvEntry(..)
  , InventoryState(..)
  , Landmark(..)
  , LandmarkPick(..)
  , TeleportEntry(..)
  , LandmarkPopulation(..)
  , MapRegionInfo(..)
  , MapTileEntry(..)
  , RegionPick(..)
  , didYouMeanLine
  , mapWishPlace
  , pickRegionByName
  , NearbyAvatar(..)
  , PayDialogData(..)
  , PayShown(..)
  , payWhat
  , PickedObject(..)
  , ContextMenuData(..), BuildState(bsSelectedObjects), guiForgetObjects, guiSetBuildSelection   -- oldNumberSuite
  , PendingNotifType(..)
  , PendingNotification(..)
  , ServerLandmark(..)
  , ServerLandmarks(..)
  , ServerOutfit(..)
  , WorldMapState(..)
  , serverOutfitRows
  , closeFocusedPanelByToggleId
  , refreshServerLandmarks
  , serverLandmarksFrom
  , clearUndoFor
  , landmarkComebackLine
  , landmarkHiddenStep
  , renameToSend
  , visibleLandmarkRows
  , dockPanel
  , dockSharesFromLines
  , dockSlotFromWire
  , dockSlotToWire
  , dockSlotWidthPx
  , panelDockShare
  , pxToDockShare
  , showDockShare
  , loadDockLayout
  , loadIMHistory
  , saveIMHistory
  , gcMutedParticipants
  , guiAddGroupIMMessage
  , guiCacheName
  , guiGroupChatAgentEnter
  , guiAddQuestionToast
  , guiAddToast
  , guiDismissToast
  , loadPanelState
  , guiApplyCofSnapshot
  , guiAddGroupChatSession, guiConvChildLabel, guiRemoveIMSession   -- the last two: groupTabsSuite
  , guiApplyPayPrice
  , guiClosePayDialog
  , guiMarkWorn
  , guiSetBusyMode
  , guiSetOurAgentId
  , guiTogglePanel
  , worldMapShowAt
  , newGUIStateWith
  , loadPreferences
  , savePreferences
  , newInventoryState
  , panelNameFromToggleId
  , saveDockLayout
  , ScriptDialogData(..)
  , savePanelStateSnapshot
  , undockPanel
  , SavedWindowRect(..)
  , LaunchRect(..)
  , LaunchRectSource(..)
  , parseWindowRect
  , renderWindowRect
  , captionOnWorkArea
  , chooseLaunchRect
  , EventDetail(..)
  , EventSearchResult(..)
  , EventSearchState(..)
  , PlaceDetail(..)
  , PlacesSearchResult(..)
  , PlacesSearchState(..)
  , SearchTab(..)
  , UnifiedSearchState(..)
  )
import Viewer.GUI.Panels
  ( PanelContext(..)
  , landmarkPeopleColor
  , renderCommandsDialog
  , renderChat   -- chatLinksSuite
  , applyDock
  , dockBand
  , dockNamedPanel
  , dockSlotRect
  , renderToasts
  , floatNamedPanel
  , panelFloatWindowName
  , panelsChromeDock
  , ChromePlacement(..)
  , panelsChromePlacement
  , chromeRefit
  , panelsChromeMemoKey
  , panelsChromeRect
  , toolbarTabHeight
  , toolbarTabFont
  , processUIEvents
  , renderMuteList
  , staleForcedKeys
  , forgetRedockedRects
  , renderPanelControl
  , renderAllPanels
  , ellieDeclaredPlacement
  , renderFriends
  , renderIM
  , renderNotificationModal
  , renderPayDialog
  )
import Viewer.EventQueue (EQCallback(..), dispatchOne)
import Viewer.GUI.ChatPanel (renderGroupChatPanel)
import Viewer.GUI.MessageWiring (answerWhenBusy, wireChat, wireChatterBoxAgentListUpdate, wireChatterBoxInvitation, wireChatterBoxSessionEvent, wireChatterBoxSessionStart, wireInstantMessage, wireScriptDialog, wireFriendRightsUpdate)
import Viewer.GUI.ChatPanel (renderGroupChatPanel)
import Viewer.GUI.EventHandlers (ViewerActions(..), groupChatTick, handleChatInput, handleTypingIndicators, handleUIEvents, openPayDialog, openPayDialogWith, payPriceTick)
import Viewer.PayPrice (decodePayPriceReply)
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.GUI.WidgetIds as WidgetIds
import Viewer.GUI.EventHandlers (handleChatInput)   -- chatCommandsSuite
import qualified Viewer.BuildPackets as BP   -- oldNumberSuite
import Viewer.InventoryDirty (installInventoryHooks, notifyInventoryCapChanged, notifyInventoryDirty)   -- inventoryAsideSuite
import Viewer.InventoryHandler (preloadPauseS, startInventoryPreload)
import qualified Viewer.ScriptPermissions as ScriptPermissions   -- toastButtonSuite
import qualified Viewer.LandmarkAsset as LA
import Viewer.GUI.StatusBar (workTopDeferLimit)
import Viewer.GUI.UnifiedSearch (renderUnifiedSearch, searchSplitterId)
import Viewer.GUI.PeopleSearch (withPeopleSplitter, peopleSplitterId, peopleDetailDrag)
import Viewer.InventoryModel
import Viewer.GUI.RLVPanel (renderRLVPanel)
import Viewer.LaunchDisposition
import Viewer.Login (LoginCredentials(..), LoginError(..), buildLoginParams, buildLoginParamsWith, effectiveStartLocation, hashPassword, loginCredentialsAfterSuccess, loginWithPasswordForms, loginMfaPrompt, loginRetryCredentials, passwordRefusedAdvice, renderLoginFailure)
import Viewer.LoginMfa
import qualified System.Directory as Dir
import qualified Data.Time.Clock as Clock
import Viewer.LoginMachine (fallbackMachineIdentity)
import Viewer.LaunchManifest (redactLaunchManifestEnv, maskAvatarId, maskAvatarName, maskFreeText, maskProfileId, maskGroupId, animStateKeysLine, storeOrphanUuidField, logLineHasKey)
import LLCommon.LLSD (LLSD(..), llsdArray, llsdMap)
import Viewer.ParcelMusicCore (ParcelGeneral(..), parcelGeneralUnknown, generalSummary, replyIsOwnLand)
import Viewer.LoginMenu
import Viewer.HudMove (hudMatSweep)
import Viewer.Materials (rememberMaterial)
import Viewer.LoginProviderTiles
import Viewer.LoginProfiles
import Viewer.LaunchManifest (objectKeyForLog, objectNameForLog)   -- privacyMaskPeopleSuite
import qualified Viewer.Dpapi as Dpapi
import Viewer.PreSession (LoginMenuShot(..), importOfferAtChooserStart, parseLoginMenuShot)
import qualified Viewer.Frame.UploadShots as UploadShots
import Viewer.RLVState (newRLVStateData)
import Viewer.RLVState (RLVActions(..), RLVStateData(..))        -- rlvChannelSuite
import Viewer.RLVState (RLVWornAtt(..), rlvRules, rlvBlocksStand, rlvBlocksSit, rlvReadChatRules, rlvOutgoingChat)   -- rlvRulesSuite
import Viewer.RLV (processRLVMessage, rlvKnownCommands)
import Viewer.RLVLocks (RLVGate(..), RLVOrigin(..), RLVLayer(..), rlvGateDetach, rlvGateAttach, rlvGateOutfit)
import qualified Viewer.RLV as RLV (rlvBlacklistAnswer)          -- rlvAnswersSuite
import qualified Viewer.RLVState as RLVState (rlvIgnoredRules)   -- rlvAnswersSuite
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit
  ( UdpConfig(..)
  , handlePacket
  , newUdpConfig
  , noteHandOff
  , arriveByTeleport
  , tpArrivalsRef
  , countTpArrival
  , selfAnimSourcedRef
  , noteOwnAnimSources
  , parseUpdateCreateInventoryItem
  , sendTeleportLureRequest
  , sendFriendshipOffer
  , sendFriendshipAnswer
  , sendGrantUserRights
  , sendInstantMessage
  , sendTeleportOffer
  , createInventoryItemPacket
  , regionHandleRequestPacket
  , decodeRegionIDAndHandleReply
  , landmarkCreateBegin
  , landmarkCreateReplied
  , landmarkCreateExpired
  , groundSitStart
  , groundSitForget
  , groundSitStep
  , isGroundSitting
  , standFromGround
  , sendStand
  , sendSitRequest
  , sendTeleportHome
  , sendTeleportToRegion
  , teleportRequestClear
  )
import Viewer.MusicSwitch (MusicOrder(..), musicEvent, musicOrder)
import Viewer.UITypes
  ( KitOp(KitBroadcastWindowSize, KitBodyBegin, KitListBegin, KitSuiteBegin, KitSuiteEnd, KitSuiteInk
         , KitSuiteInkPop, KitSuiteButton, KitSuiteTile, KitSuiteSwitch, KitSuiteThemePicker, KitSuiteCaption
         , KitSuitePersona)
  , UICmd(..)
  , UICmdRaw(..)
  , UIEvent(..)
  , cmdToRaw
  , cmdsToRaws
  , uiButton
  , uiColorButtonSized
  , uiDrawRectFilledRounded
  , uiPopFont
  , uiPushFont
  , uiSetCursorPos
  , uiSetWindowPos
  , uiSpacer
  )
import Viewer.WndProc (makeWndProc, movementKeyAllowed, keptFromPanels, setKey, keyMoveLabel, takeOffDue)
import Viewer.Splash (splashFlagsForTest, splashThreadGone)   -- [ESC-PICTURE]
import qualified Viewer.UiHidden as Away
import Viewer.Camera (defaultInput, LensShift(..), setProjLensShift, mat4Perspective, radians)
import Viewer.GUI.ViewRect (ViewRect(..), centralKnown, viewRectFor, lensShiftsFor, wedgeEdges, wedgeBand)
import Viewer.SceneCullFFI (extractFrustumPlanes)
import Viewer.SetHome
import qualified Viewer.Camera as KeysCam (InputState(..), CameraState(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (pokeByteOff)
import Foreign.Marshal.Array (peekArray)
import Viewer.AutoRun (wTapStep)
import Viewer.ParcelPoll (ParcelPollState(..), PollWhy(..), initialParcelPoll, parcelPollAfter, parcelPollDue)
import qualified Viewer.Frame.ProtectStage as PS
import qualified Viewer.SessionDeath as SD
import Viewer.TeleportFailurePolicy (teleportFailureText)
import qualified Viewer.Suite.Menu as SM
import qualified Viewer.Suite.Render as SR
import LLXml.XMLRPC (XmlRpcValue(..), lookupStruct, rpcString)
import RtsPin (rtsPinCheck)


-- | The keyboard state GetKeyState reads, for this thread only (256 bytes, 0x80 = held). The real keyboard is not touched.
foreign import ccall unsafe "SetKeyboardState" gateSetKeyboardState :: Ptr Word8 -> IO Int32

-- | [KEEPPLACE] What the two engine measurements say from now on: the menu bar's end, the free rectangle (left, top, right, bottom).
foreign import ccall unsafe "renderer_gate_set_band" gateSetBand :: Float -> Float -> Float -> Float -> Float -> IO ()

data GateFailure = GateFailure String
  deriving (Show)

instance Exception GateFailure

gateAssert :: String -> Bool -> IO ()
gateAssert label condition =
  unless condition (throwIO (GateFailure label))

containsMetaWorldLanguage :: Text -> Bool
containsMetaWorldLanguage raw =
  let folded = T.toCaseFold raw
  in any (`T.isInfixOf` folded)
      [ "outside my world"
      , "outside world"
      , "real world"
      , "as an ai"
      , "i can't help with things outside"
      ]

duplicates :: Ord a => [a] -> [a]
duplicates values =
  [value | grouped@(value:_) <- group (sort values), length grouped > 1]

-- 2026-09-20 (dC, R95a): OPTIONAL SINGLE-SUITE FILTER.
--
-- Every suite in this binary runs in ONE process, so an abort in an early suite stops every
-- suite after it. From 09-20 to 11-05 `ellieSuite` threw HARNESS_PREREQ ("unset token was not
-- loud") on every run, so `panelSuite` -- the suite that gates the dock geometry -- never ran
-- in a full run. That was NOT a box problem: the check looked for "unset", a word the
-- no-provider message (Viewer.Ellie.submissionProvider) has not contained since 13f85fb00
-- (09-13). 2026-11-05 (lane-HP): the check asserts that message's own phrases (see the
-- `withClearedEllieEnvironment` block in `ellieSuite`), so a full run can reach every suite again.
--
--   m31-gate-phase01 <suite>   runs exactly that one suite (ffi | reducer | registry | ellie |
--                              inventory | launch | login | tp_offer | tp_controls | panels)
--   m31-gate-phase01           runs everything, byte-identical to before
--
-- A filtered run prints M31_GATE PARTIAL / PHASE01_GATE PARTIAL and NEVER the full PASS line,
-- so a single green suite can never be mistaken for the whole gate.
main :: IO ()
main = do
  -- As the viewer does at its start: over ssh the console has code page 437, and a log line with a long dash ended the gate.
  StdIO.hSetEncoding StdIO.stdout StdIO.utf8
  StdIO.hSetEncoding StdIO.stderr StdIO.utf8
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- [SMALLFILE-WRITER] 2026-11-05: these cases save a file and read its bytes straight back (gui_state / dock_layout
  -- persistence round-trips), so the writer runs INLINE here (the opt-out = the old synchronous path). The async
  -- writer's own behaviour is checked by small-file-writer-selftest. Must be set before the first save.
  setEnv "OPENGIRL_SMALLFILE_ASYNC" "0"
  argv <- getArgs
  case argv of   -- [INDEX-NUMBER] the second program of indexNumberSuite
    ["--index-number", n] -> putStrLn (indexAnswer n) >> exitSuccess
    _                     -> pure ()
  start <- getCurrentDirectory
  root <- findRepoRoot start
  setCurrentDirectory root
  let only = case argv of
               (name : _) -> Just name
               []         -> Nothing
  outcome <- try (runGate only root) :: IO (Either GateFailure ())
  case outcome of
    Left (GateFailure reason) -> do
      putStrLn ("GATE FAILURE: " ++ reason)
      putStrLn ("M31_GATE FAIL class=" ++ gateFailureClass reason ++ " evidence=in-process")
      exitFailure
    Right () -> case only of
      Nothing   -> putStrLn "M31_GATE PASS class=NONE evidence=in-process"
      Just name -> putStrLn ("M31_GATE PARTIAL suite=" ++ name ++ " PASS class=NONE evidence=in-process")

-- 2026-11-04 (lane-ALPHA, C1): the class on the FAIL line says what failed. A landmarks
-- scan/derive/render/click hit is a fault in the code under test (class=LANDMARKS), not a
-- missing prerequisite. "landmarks.scan.sources" (too few sources = wrong checkout/cwd) is a
-- prerequisite; every other suite's label is unchanged here.
-- 2026-12-06 [ELLIE-AUTH r7] (Envy): the Ellie header row's asserts all start "ellie header".
-- Its NEG on r4 failed by the row's own assert and still printed class=HARNESS_PREREQ, which
-- sends the next reader to the harness; a regression of that row is class=ELLIE_HEADER.
gateFailureClass :: String -> String
gateFailureClass reason
  | "landmarks.scan.sources" `isPrefixOf` reason = "HARNESS_PREREQ"
  | "landmarks." `isPrefixOf` reason             = "LANDMARKS"
  | "ellie header" `isPrefixOf` reason           = "ELLIE_HEADER"
  | "chat_commands." `isPrefixOf` reason         = "CHAT_COMMANDS"  -- [CMD-SPOKEN] a command is said in public
  | "group_blocked." `isPrefixOf` reason         = "GROUP_BLOCKED"  -- [GROUP-BLOCKED] a blocked person is heard in a group
  | "im_log_name." `isPrefixOf` reason           = "IM_LOG_NAME"    -- [IM-LOG-NAME] a conversation is logged under another name
  | "im_whose." `isPrefixOf` reason              = "IM_WHOSE"       -- [IM-WHOSE] a click acts on another conversation
  | "group_tabs." `isPrefixOf` reason            = "GROUP_TABS"     -- [GROUP-TABS] another group is highlighted than the open one
  | "unmute_one." `isPrefixOf` reason            = "UNMUTE_ONE"     -- [UNMUTE-ONE] a double click unmutes two people
  | "chat_links." `isPrefixOf` reason            = "CHAT_LINKS"     -- [CHAT-LINKS] a link's click opens something else
  | "ellie_incoming." `isPrefixOf` reason        = "ELLIE_INCOMING"
  | "line_start." `isPrefixOf` reason            = "LINE_START"     -- [LINE-START] a typed line goes somewhere else than it says
  | "command_names." `isPrefixOf` reason         = "COMMAND_NAMES"  -- [NAMES] a command acts for somebody who was not meant
  | "friend_rights." `isPrefixOf` reason         = "FRIEND_RIGHTS"  -- [RIGHTS] a friend gets another right than the one we named
  | "camera." `isPrefixOf` reason                = "CAMERA"   -- [CAM-CARRY] a camera rule regressed
  | "suite." `isPrefixOf` reason                 = "SUITE"    -- [SUITE] a --suite menu rule regressed
  | "layout_seed." `isPrefixOf` reason           = "LAYOUT_SEED"  -- [SEED] a saved notice is in the shipped layout
  | "friend." `isPrefixOf` reason                = "FRIEND"   -- [A5] an answer to a friendship offer regressed
  | "rts_pin: " `isPrefixOf` reason              = "RTS_PIN"  -- [RTS-PIN] linked runtime /= pinned runtime
  | "damaged_cache." `isPrefixOf` reason         = "DAMAGED_CACHE"  -- a damaged texture file is used instead of fetched
  | "tp_dest_retire." `isPrefixOf` reason        = "TP_DEST_RETIRE"  -- [SEED404] C2 retire-before-connect
  | "loop_end." `isPrefixOf` reason              = "LOOP_END"  -- [NO-END] a session stops listening to its region by the clock
  | "anim_limit." `isPrefixOf` reason            = "ANIM_LIMIT"  -- [ANIM-LIMIT] decoded animations fill the memory in a full club
  | "rlv." `isPrefixOf` reason                   = "RLV"      -- [RLV-LIST] what we say about RLV rules is not what we do
  | "toast." `isPrefixOf` reason                 = "TOAST"    -- [TOAST-BTN] a toast's button answers another toast
  | "old_number." `isPrefixOf` reason            = "OLD_NUMBER"  -- [OBJECT-NUMBER] an order goes to another object of the same number
  | "map_tile." `isPrefixOf` reason              = "MAP_TILE"  -- [MAP-TILE] a map tile's pixels, or one that never ends
  | "index_number." `isPrefixOf` reason          = "INDEX_NUMBER"  -- [INDEX-NUMBER] an index is read without a bound
  | "keep_place." `isPrefixOf` reason            = "KEEP_PLACE"    -- [KEEPPLACE] a moved window jumps back to the middle
  | "no upload" `isPrefixOf` reason              = "NO_UPLOAD"  -- this version cannot upload a model (NoUpload.hs)
  | otherwise                                    = "HARNESS_PREREQ"

runGate :: Maybe String -> FilePath -> IO ()
runGate only root = do
  let run name act = case only of
        Just want | want /= name -> pure ()
        _                        -> act
  run "ffi"         (ffiStubCoverageSuite root)
  run "reducer"     (runReducerSelfTest root)
  run "registry"    (withFreshDirectory "registry" $ \_ -> registrySuite)
  run "ellie"       (withFreshDirectory "ellie" $ \_ -> ellieSuite root)
  run "ellie_incoming" (ellieIncomingSuite root)
  run "inventory"   (inventorySuite root)
  run "launch"      launchManifestSuite
  run "privmask"    (privacyMaskSuite root)
  run "layout_seed" (layoutSeedSuite root)
  run "rlv_rules"   rlvRulesSuite
  run "index_number" indexNumberSuite
  run "keep_place"  keepPlaceSuite
  run "index_rule"  (indexRuleSuite root)
  run "login"       (loginMenuSuite root)
  run "rlv_panel"   rlvPanelSuite
  run "tp_offer"    teleportOfferSuite
  run "friend_offer" friendshipOfferSuite
  run "group_line" groupLineSuite
  run "rlv_answers" rlvAnswersSuite
  run "talk_number" talkNumberSuite
  run "busy_answer" busyAnswerSuite
  run "chat_news" chatNewsSuite
  run "channel_number" channelNumberSuite
  run "dead_settings" deadSettingsSuite
  run "inv_aside" inventoryAsideSuite
  run "im_closed" messagesClosedSuite
  run "im_x" messagesXSuite
  run "group_blocked" groupBlockedSuite
  run "im_log_name" imLogNameSuite
  run "im_whose" imWhoseSuite
  run "group_tabs" groupTabsSuite
  run "unmute_one" unmuteOneSuite
  run "popout_stays" popOutStaysSuite
  run "popout_seen" popOutSeenSuite
  run "bars_stay" barsStaySuite
  run "twin_names" twinNamesSuite
  run "script_box" scriptBoxSuite
  run "link_end" linkEndSuite
  run "link_search" linkSearchSuite

  run "map_tile" mapTileSuite
  run "group_chat"  groupChatSuite
  run "chat_windows" chatWindowsSuite
  run "group_panel" groupPanelSuite
  run "toast_buttons" toastButtonSuite
  run "old_number"  oldNumberSuite
  run "old_number_tp" (oldNumberTeleportSuite root)
  run "tp_controls" teleportControlsSuite
  run "tp_dest_retire" (tpDestRetireSuite root)
  run "loop_end"    (loopEndSuite root)
  run "anim_limit"  animLimitSuite
  run "alpha_bug"   (alphaBugSuite >> jumpLandingRows root >> groundSitRows root >> mapTileGateRows root >> mapPlaceGateRows >> mapJpegGateRows root >> poolFullGateRows root >> hudMatsGateRows >> damagedCacheGateRows root >> setHomeRows root)
  run "rlv_status"  rlvStatusSuite
  run "rlv_channel" rlvChannelSuite
  run "chat_commands" (withFreshDirectory "chat-commands" $ \_ -> chatCommandsSuite)
  run "chat_links"  (withFreshDirectory "chat-links" $ \_ -> chatLinksSuite)
  run "line_start"  lineStartSuite
  run "friend_rights" (withFreshDirectory "friend-rights" $ \_ -> friendRightsSuite)
  run "command_names" (withFreshDirectory "command-names" $ \_ -> commandNamesSuite)
  run "panels"      (panelSuite root)
  run "landmarks"   (landmarksSuite root)
  run "dock"        (dockSlotWidthSuite >> dockCornerDropSuite >> dockFloatDockSuite >> dockRedockSameSlotSuite >> gui6ChromeSuite >> panelsFloatKeepSuite >> drawRangeGuardSuite)
  run "dp_slice"    dpSliceSuite
  run "window_rect" windowRectSuite
  run "camera"      (cameraDblClickSuite root)
  run "widget_bands" (widgetBandsSuite root)
  run "splitters"   splittersSuite
  run "viewrect"    viewRectSuite
  run "suite"       (suiteMenuSuite root)
  run "rts_pin"     (rtsPinSuite root)
  run "no_upload"   (noUploadSuite root)
  case only of
    Nothing   -> putStrLn "PHASE01_GATE PASS ffi_stubs=PASS reducer=PASS registry=PASS ellie=PASS inventory=PASS launch_manifest=PASS login_menu=PASS tp_offer=PASS tp_controls=PASS alpha_bug=PASS panels=PASS viewers=0"
    Just name -> putStrLn ("PHASE01_GATE PARTIAL suite=" ++ name ++ " (filtered run -- NOT the whole gate)")

-- [RTS-PIN] 2026-12-23 (lane-SUITE, Envy): the runtime our builds link = the one tools/rts_runtime.txt pins (RtsPin.hs).
rtsPinSuite :: FilePath -> IO ()
rtsPinSuite root =
  rtsPinCheck root >>= either (throwIO . GateFailure . ("rts_pin: " ++)) (putStrLn . ("RTS_PIN_GATE " ++))

-- Uploading a model costs L$, and this version cannot do it (Envy, 2026-12-23) ----
-- "NoUpload" has the rules and says when it can go. Read here: the program of the viewer (app/ without the selftests), src/ and the
-- cabal file. Each rule is also shown a mistake that it has to notice.
noUploadSuite :: FilePath -> IO ()
noUploadSuite root = do
  programs <- filter (\path -> not ("Selftest" `isInfixOf` takeFileName path)) <$> haskellSourcesUnder (root </> "app")
  sources  <- haskellSourcesUnder (root </> "src")
  files <- forM ((root </> "opengirlH.cabal") : programs ++ sources) $ \path -> do
    text <- BSC.filter (/= '\r') <$> BS.readFile path
    pure (map (\c -> if c == '\\' then '/' else c) (makeRelative root path), text)
  let faults  = uploadFaults files
      planted = plantedUploads files
      blind   = [ rule ++ " in " ++ fst file | (rule, file) <- planted, not (any ((rule ++ ": ") `isPrefixOf`) (faultsIn file)) ]
  gateAssert ("no upload: " ++ intercalate "; " (take 8 faults)) (null faults)
  gateAssert ("no upload NEGCTL: planted and not noticed: " ++ intercalate ", " blind) (null blind)
  putStrLn ("NO_UPLOAD_GATE PASS files=" ++ show (length files) ++ " planted=" ++ show (length planted) ++ " noticed=" ++ show (length planted))

-- SC-EV D1 (lane-HPC 2026-11-25) ----------------------------------------------
-- The distance-protect shard's slice by index (PS.dpSliceMap, the default) must equal the pre-D1
-- list form (PS.dpSliceList) for EVERY cursor of the production chunking (4 slices,
-- MeshEviction.distProtSlices), including the short last slice and the empty one past the end,
-- over sizes with every remainder mod 4. It can fail: the cover and neighbour-cursor rows catch
-- an off-by-one index, and n = 1001 pins a short last slice.
dpSliceSuite :: IO ()
dpSliceSuite = do
  let slices = 4 :: Int
      sizes = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 17, 1001, 20003] :: [Int]
      mapOf n = Map.fromList [ (fromIntegral k * 7 + 3 :: Word32, k) | k <- [0 .. n - 1] ]
  forM_ sizes $ \n -> do
    let m = mapOf n
        chunkSz = max 1 ((n + slices - 1) `div` slices)
    forM_ [0 .. slices] $ \cursor ->
      gateAssert ("dp.slice.map==list n=" ++ show n ++ " cursor=" ++ show cursor)
        (PS.dpSliceMap chunkSz cursor m == PS.dpSliceList chunkSz cursor m)
    gateAssert ("dp.slice.covers n=" ++ show n)
      (concatMap (\c -> PS.dpSliceMap chunkSz c m) [0 .. slices - 1] == Map.elems m)
  let big = mapOf 1001
  gateAssert "dp.slice.short-last n=1001" (length (PS.dpSliceMap 251 3 big) == 248)
  gateAssert "dp.slice.neighbour-differs n=1001"
    (and [PS.dpSliceMap 251 c big /= PS.dpSliceList 251 (c + 1) big | c <- [0 .. 2]])
  putStrLn "DP_SLICE_GATE PASS sizes=13 cursors=0..4 map==list covers=all short-last=248"

-- [KEEPPLACE] A window that somebody moved stays where it is when the UI was away (F6) and comes back (F5, Esc). The engine
-- measures the menu bar and the docks from the frame before: in the first list after the way back there was no menu bar yet
-- (0) and no docked panel, five frames later both are there again. The World Map stands for the floating windows that are put
-- in their place when a measurement changes, Nearby for the corner slots.
keepPlaceSuite :: IO ()
keepPlaceSuite = do
  inventory <- newInventoryState
  let context w h = (landmarksGateContext inventory) { pcWinWidth = w, pcWinHeight = h }
      whole w h = gateSetBand 27 0 57 w (h - 40)       -- the menu bar, the status bar and the toolbar are there
      bare w h = gateSetBand 0 0 0 w h                 -- a frame without any of them
      -- every window that this list puts in its place by force: x, y, width, height
      forced = go Nothing Nothing
      go _ size (SetWindowPosAlways x y : rest) = go (Just (x, y)) size rest
      go at _ (SetWindowSizeAlways w h : rest) = go at (Just (w, h)) rest
      go at size (BeginWindow label : rest) = named at size label rest
      go at size (BeginWindowClose _ label : rest) = named at size label rest
      go _ _ (EndWindow : rest) = go Nothing Nothing rest
      go at size (_ : rest) = go at size rest
      go _ _ [] = []
      named (Just (x, y)) (Just (w, h)) label rest = (label, (x, y, w, h)) : go Nothing Nothing rest
      named _ _ _ rest = go Nothing Nothing rest
      ours cmds = [ w | w@(label, _) <- forced cmds, any (`T.isInfixOf` label) ["World Map", "Nearby"] ]
      fresh = do
        gs <- newGUIStateWith (Map.insert "WorldMap" True (Map.insert "Nearby" True PanelSpec.defaultPanelState))
        modifyIORef' (gsDockLayout gs) (\dl -> dl { dlSlots = Map.singleton DockTR "Nearby" })
        let list w h = do { cmds <- renderAllPanels gs (context w h); Away.uiListBuilt gs; pure (ours cmds) }
        whole 1920 1080
        first <- list 1920 1080
        again <- list 1920 1080
        pure (gs, list, first, again)
      away gs = Away.hideUi gs >> bare 1920 1080
  (gs1, list1, first, again) <- fresh
  gateAssert ("keep_place.start: the first list puts both windows in their place: " ++ show first) (length first == 2)
  gateAssert ("keep_place.steady: the next one leaves them alone: " ++ show again) (null again)
  away gs1
  _ <- Away.showUi "gate"
  back1 <- list1 1920 1080
  whole 1920 1080
  back2 <- list1 1920 1080
  -- Away again before the engine has measured the whole UI once.
  away gs1
  _ <- Away.showUi "gate"
  twice1 <- list1 1920 1080
  away gs1
  _ <- Away.showUi "gate"
  twice2 <- list1 1920 1080
  whole 1920 1080
  twice3 <- list1 1920 1080
  -- The window got smaller while the UI was away: now both have to be put in their place, inside the new one.
  Away.hideUi gs1
  bare 1100 640
  _ <- Away.showUi "gate"
  small1 <- list1 1100 640
  whole 1100 640
  small2 <- list1 1100 640
  small3 <- list1 1100 640
  gateSetBand 0 0 0 0 0
  gateAssert ("keep_place.back: a hide and the way back move no window, first and second list: " ++ show (back1, back2))
    (null back1 && null back2)
  gateAssert ("keep_place.twice: nor do two in a row: " ++ show (twice1, twice2, twice3)) (null twice1 && null twice2 && null twice3)
  -- The first list counts by itself: with the places of the bigger window it would put the corner panel outside.
  let inside (x, y, w, h) = x >= 0 && y >= 0 && x + w <= 1100.5 && y + h <= 640.5
  gateAssert ("keep_place.smaller: in a smaller window the first list brings both into view, then they stay: "
      ++ show (small1, small2, small3))
    (length small1 == 2 && all (inside . snd) (small1 ++ small2) && null small3)
  putStrLn "KEEP_PLACE_GATE PASS windows=2 ways=3"

-- [INDEX-NUMBER] Every index in a material (picture, sampler, texture coordinates) is a small whole number and is read with a
-- bound. The large ones are asked in a second program (this one, started again) with a time limit.
indexAnswer :: String -> String
indexAnswer n = "INDEX " ++ show (Aeson.decodeStrict' (BSC.pack n) >>= exactIndex) ++ " NORMAL "
  ++ maybe "refused" (uuidToString . gmeNormalTex) (parseGLTFJSON (BSC.pack material))
 where
  picture k = "{\"uri\":\"" ++ uuidToString (testUuid k) ++ "\"}"
  material = "{\"asset\":{\"version\":\"2.0\"},\"images\":[" ++ picture 0x71 ++ "," ++ picture 0x72 ++ "]"
    ++ ",\"textures\":[{\"source\":0},{\"source\":1}],\"materials\":[{\"normalTexture\":{\"index\":" ++ n ++ "}}]}"

indexNumberSuite :: IO ()
indexNumberSuite = do
  let picture k = uuidToString (testUuid k)
      top = show (maxBound :: Int)
      wanted =
        [ ("0", "INDEX Just 0 NORMAL " ++ picture 0x71), ("1", "INDEX Just 1 NORMAL " ++ picture 0x72)
        , ("1.0", "INDEX Just 1 NORMAL " ++ picture 0x72), ("10e-1", "INDEX Just 1 NORMAL " ++ picture 0x72)
        , ("2", "INDEX Just 2 NORMAL refused"), ("3e2", "INDEX Just 300 NORMAL refused")
        , ("1.5", "INDEX Nothing NORMAL refused"), ("-1", "INDEX Nothing NORMAL refused")
        , (top, "INDEX Just " ++ top ++ " NORMAL refused")
        , (show (toInteger (maxBound :: Int) + 1), "INDEX Nothing NORMAL refused")
        , ("1e-1000000000", "INDEX Nothing NORMAL refused") ]
      wrong = [ (n, got) | (n, want) <- wanted, let got = indexAnswer n, got /= want ]
      refused = "INDEX Nothing NORMAL refused"
  gateAssert ("index_number.small: ordinary numbers are read as before, wrong: " ++ show wrong) (null wrong)
  exe <- getExecutablePath
  let ask seconds n = do
        r <- timeout (seconds * 1000000) (readProcessWithExitCode exe ["--index-number", n] "")
        pure $ case r of
          Just (ExitSuccess, out, _) -> takeWhile (`notElem` ("\r\n" :: String)) out
          Just (code, _, err)        -> show code ++ " " ++ take 200 err
          Nothing                    -> "no answer in " ++ show seconds ++ " s"
  first <- ask 60 "1"
  gateAssert ("index_number.second_program: it does not answer an ordinary number: " ++ first) (first == indexAnswer "1")
  big <- forM ["1e10000000", "1e1000000000"] $ \n -> (,) n <$> ask 20 n
  gateAssert ("index_number.big: a huge number has to be refused at once: " ++ show big) (all ((== refused) . snd) big)
  putStrLn ("INDEX_NUMBER_GATE PASS small=" ++ show (length wanted) ++ " big=" ++ show (length big))

-- [INDEX-NUMBER] The rule for all of src/ and app/: whole numbers out of a file or an answer are read with toBoundedInteger.
-- The old model loader is switched off and left out (Mesh.Upload, meshUploadEnabled = False).
indexRuleSuite :: FilePath -> IO ()
indexRuleSuite root = do
  sources <- (++) <$> haskellSourcesUnder (root </> "src") <*> haskellSourcesUnder (root </> "app")
  gateAssert ("index_number.sources: only " ++ show (length sources) ++ " files under src/ and app/") (length sources > 300)
  let word = "floating" ++ "OrInteger"
      asleep = ["src/Viewer/Mesh/GLTFLoader.hs"]
      code l = if "--" `isPrefixOf` dropWhile isSpace l then "" else l
  hits <- fmap concat $ forM sources $ \p -> do
    text <- BS.readFile p
    let path = map (\c -> if c == '\\' then '/' else c) (makeRelative root p)
    pure [ path ++ ":" ++ show i | BSC.pack word `BS.isInfixOf` text, path `notElem` asleep
                                 , (i, l) <- zip [1 :: Int ..] (lines (BSC.unpack text)), word `isInfixOf` code l ]
  gateAssert ("index_number.rule: " ++ word ++ " has no bound, use toBoundedInteger: " ++ intercalate ", " hits) (null hits)
  putStrLn ("INDEX_RULE_GATE PASS files=" ++ show (length sources))

-- [RLV-LIST] The one list of RLV rules (Viewer.RLVState.rlvRules) against the code. An object holds each rule alone, in every
-- form a script sends, and what the USER can do then (stand up, sit down, say, shout, whisper, take off, attach, put on and
-- take off clothes: the functions those paths ask) is compared with no rule at all. Something changes = the list has to say
-- "applied", nothing changes = it must not. Every command the parser's table names has to be in the list.
rlvRulesSuite :: IO ()
rlvRulesSuite = do
  let names = map fst rlvRules
      collar = T.pack (uuidToString (testUuid 0x61))
      item   = T.pack (uuidToString (testUuid 0x62))
      userCan said = do
        st <- newRLVStateData
        forM_ said $ \line -> processRLVMessage st line collar "collar"
        let gate = Just RLVGate
              { rgState = st, rgWorn = pure [RLVWornAtt item collar (Just 2)]      -- worn on the skull
              , rgItemRoot = \_ -> pure (Just collar), rgRootOf = \_ -> pure (Just collar), rgNotice = \_ -> pure () }
        chat   <- rlvReadChatRules st
        noUp   <- rlvBlocksStand st
        noDown <- rlvBlocksSit st
        off    <- rlvGateDetach gate RLVUser "gate" item
        on     <- rlvGateAttach gate RLVUser "gate" (Just 2) False
        wear   <- rlvGateOutfit gate RLVUser "gate" True (RLVLayerType 4)
        strip  <- rlvGateOutfit gate RLVUser "gate" False (RLVLayerType 4)
        pure ((noUp, noDown), [ rlvOutgoingChat chat kind 0 "hello" | kind <- [1, 2, 3] ], (off, on), (wear, strip))
  gateAssert ("rlv.rules.duplicate: " ++ show (duplicates names)) (null (duplicates names))
  gateAssert ("rlv.rules.names: " ++ show (length names))
    (length names > 100 && all (T.all (\c -> c == '_' || (c >= 'a' && c <= 'z'))) names)
  let unlisted = [ n | (n, _) <- rlvKnownCommands, n /= "clear", n `notElem` names ]
  gateAssert ("rlv.rules.unlisted: " ++ show unlisted) (null unlisted)
  free <- userCan []
  wrong <- fmap concat $ forM rlvRules $ \(name, applied) -> do
    held <- forM ["=n", ":skull=n", ":5=add"] $ \form -> userCan ["@" <> name <> form]
    let changes = any (/= free) held
    -- emote: its exception is granted without being asked for, so nothing can change
    pure [ (name, applied) | name /= "emote", changes /= applied ]
  gateAssert ("rlv.rules.list-says-what-the-code-does-not: " ++ show wrong) (null wrong)
  putStrLn ("RLV_RULES_GATE PASS rules=" ++ show (length names) ++ " applied=" ++ show (length (filter snd rlvRules))
    ++ " list==code")

-- FFI stub-coverage gate ----------------------------------------------------

-- test/Gate/ffi_stubs.c carries link-only definitions for the engine-DLL symbols
-- that the gate's copy of the opengirlH library refers to, and its header has
-- always *said* "regenerate the link-only list from foreign imports".  Nothing
-- ever checked.  On 2026-09-14 this suite turned out not to link at all: two
-- symbols added to Renderer.FFI had no stub, and because the gate had not been
-- built in however long, nobody found out -- a suite that cannot be built also
-- cannot report a failure.  Three separate "drift catch-up" blocks in that file
-- record the same shape happening before.  This makes the sentence executable.
--
-- Note what this can and cannot do.  It runs inside the gate, so it cannot save
-- a link that is ALREADY broken.  What it does is fire while the link still
-- works, naming the stub that is missing for a module the linker has not pulled
-- in yet -- catching the drift a build ahead of the breakage rather than a
-- build behind it.
ffiStubCoverageSuite :: FilePath -> IO ()
ffiStubCoverageSuite root = do
  let stubPath = root </> "test" </> "Gate" </> "ffi_stubs.c"
      libraryRoot = root </> "src"
  defined <- Set.fromList . stubDefinedSymbols . BSC.unpack <$> BS.readFile stubPath
  -- A parse that silently collapsed would make every later check vacuously
  -- pass, which is the failure mode this whole rung exists to stop.
  gateAssert
    ("ffi.stubs.parse: only " ++ show (Set.size defined)
      ++ " symbols parsed out of " ++ stubPath ++ "; the extractor is broken")
    (Set.size defined >= 500)
  let strays = sort [ s | s <- Set.toList defined, familyOf s == Nothing ]
  gateAssert
    ("ffi.stubs.unknown-family: " ++ show (length strays)
      ++ " symbol(s) in ffi_stubs.c fall outside ffiStubFamilies, so nothing is "
      ++ "checking their family for drift -- extend ffiStubFamilies: "
      ++ intercalate ", " (take 12 strays))
    (null strays)
  sources <- haskellSourcesUnder libraryRoot
  gateAssert "ffi.stubs.sources: found no .hs under src/" (length sources > 100)
  sites <- concat <$> mapM
    (\p -> foreignImportSites (makeRelative root p) . BSC.unpack <$> BS.readFile p)
    sources
  let owned = [ site | site@(_, _, sym) <- sites, familyOf sym /= Nothing ]
      missing = [ s | s@(_, _, sym) <- owned, not (Set.member sym defined) ]
      describe (p, ln, sym) = sym ++ " (" ++ p ++ ":" ++ show ln ++ ")"
  gateAssert
    ("ffi.stubs.missing: " ++ show (length missing)
      ++ " foreign import(s) under src/ have no definition in test/Gate/ffi_stubs.c."
      ++ "  The gate exe will fail to LINK once their module enters the link."
      ++ "  Add M31_LINK_STUB entries for: "
      ++ intercalate ", " (map describe (take 12 missing))
      ++ (if length missing > 12
            then " (and " ++ show (length missing - 12) ++ " more)"
            else ""))
    (null missing)
  putStrLn ("FFI_STUB_COVERAGE PASS stubs=" ++ show (Set.size defined)
    ++ " owned_imports=" ++ show (length owned)
    ++ " missing=0 sources=" ++ show (length sources))

-- [RLV-PANEL] The RLV window claims nothing that is not so. Each rule of the list is held alone and the window is drawn: a rule
-- we apply counts as active; one we only store says "not applied", does not count as active and claims no block.
-- Its lists are plain lines: a tree is popped whether it is open or not, and one that is not open breaks the window.
rlvPanelSuite :: IO ()
rlvPanelSuite = do
  let notApplied = "Asked for by an object, not applied in this version" :: Text
      claims = ["blocked", "hidden", "limited", "Restricted:"] :: [Text]
  drawn <- forM (("nosuchrule", False) : rlvRules) $ \(name, applied) -> do
    st <- newRLVStateData
    _ <- processRLVMessage st ("@" <> name <> "=n") (T.pack (uuidToString (testUuid 0x61))) "collar"
    ui <- renderRLVPanel st
    let texts   = [ t | UIText t <- ui ]
        trees   = length [ () | TreePush _ _ <- ui ] + length [ () | TreePop <- ui ]
        saysNot = any (notApplied `T.isInfixOf`) texts
        blocks  = any (\t -> any (`T.isInfixOf` t) claims) texts
        active  = "Active restrictions: 1" `elem` texts
        ok | applied   = active && not saysNot
           | otherwise = "Active restrictions: 0" `elem` texts && "Asked for, not applied: 1" `elem` texts
                           && saysNot && not blocks
    pure ([ (name, applied, texts) | not ok ], trees)
  let (wrong, trees) = (concatMap fst drawn, sum (map snd drawn))
  gateAssert ("rlv.panel: trees=" ++ show trees ++ " wrong claims=" ++ show (length wrong) ++ " rules, first "
    ++ show (take 2 wrong)) (null wrong && trees == 0)
  putStrLn ("RLV_PANEL_GATE PASS rules=" ++ show (length rlvRules + 1) ++ " applied=active others=said-so trees=0")

-- The symbol families ffi_stubs.c owns -- i.e. the ones the engine DLL supplies
-- and the gate therefore has to stand in for.  Narrow on purpose: Win32
-- (Viewer.Win32, Viewer.Splash) resolves from user32/gdi32/kernel32/comdlg32,
-- ma_* from cbits/miniaudio.c, xcb_* is Linux-only, and the C runtime resolves
-- itself.  Stubbing any of those would shadow a real implementation rather than
-- stand in for an absent one, so widening this list is a correctness decision,
-- not a convenience.  ffi.stubs.unknown-family enforces the converse direction:
-- a stub added in a new family fails until the family is declared here.
ffiStubFamilies :: [String]
ffiStubFamilies =
  -- lod_ / occlusion_ / skin_info_ ADDED 2026-09-19 (dC), carried into the 09-20 master
  -- candidate together with their stubs: all three are engine-DLL families
  -- (Renderer.MeshBuffersFFI, Viewer.MeshCache, Viewer.EvictStage, Viewer.Occlusion.*) and
  -- all three were missing from this list, which is why the stubs for them were never
  -- demanded and the gate target stopped linking.  Same category as engine_/mesh_, not a
  -- widening for convenience: they resolve from the DLL the gate deliberately does not link.
  -- fcst_ / fcvis_ ADDED 2026-10-28 (lane-ALPHA), same reason: Viewer.Frame.Stamp and
  -- Viewer.Frame.VisCore sit in the gate's import closure, and their symbols come from the
  -- engine DLL or from a STANDALONE frame_core_*.cpp build, neither of which the gate links.
  -- upload_ ADDED 2026-12-22 (lane-UPLOAD), same reason: Viewer.Upload.Preview takes them from the engine DLL.
  ["engine_", "fcst_", "fcvis_", "feed_", "lod_", "mesh_", "occlusion_", "opj_", "refit_", "renderer_", "scene_", "skin_info_", "upload_"]

familyOf :: String -> Maybe String
familyOf sym = listToMaybe [ f | f <- ffiStubFamilies, f `isPrefixOf` sym ]

haskellSourcesUnder :: FilePath -> IO [FilePath]
haskellSourcesUnder dir = do
  entries <- listDirectory dir
  fmap (sort . concat) . forM entries $ \entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    if isDir
      then haskellSourcesUnder path
      else pure [path | takeExtension path == ".hs"]

-- Symbols DEFINED by ffi_stubs.c: the M31_LINK_STUB(...) macro form, plus the
-- handful of exact-signature definitions.  Both only count at column zero, which
-- is what keeps `#define M31_LINK_STUB(name)` and the prose comment that
-- mentions "M31_LINK_STUB(void)" out of the set -- each of those would otherwise
-- enter it as a phantom symbol.
stubDefinedSymbols :: String -> [String]
stubDefinedSymbols source = concatMap fromLine (lines source)
  where
    fromLine raw =
      let line = filter (/= '\r') raw
      in if indentedOrComment line
           then []
           else case stripPrefix "M31_LINK_STUB(" line of
                  Just rest -> [takeWhile isCIdentChar rest]
                  Nothing -> definitionName line
    indentedOrComment line = case line of
      [] -> True
      (c:_) -> c `elem` (" \t#*/" :: String)
    definitionName line
      | '(' `notElem` line = []
      | otherwise =
          let ident = reverse (takeWhile isCIdentChar
                                (reverse (takeWhile (/= '(') line)))
          in [ ident
             | not (null ident)
             , ident /= "M31_LINK_STUB"
             , not (isDigit (head ident))
             ]

isCIdentChar :: Char -> Bool
isCIdentChar c = isAlphaNum c || c == '_'

-- Symbols IMPORTED by a Haskell source.  Every foreign import in this tree
-- carries its spec string on the same line as the `foreign import` keywords
-- (checked: 791 of 793 matches, the other two being prose comments that say the
-- words), so a line scan is exact here and stays dependency-free.  "wrapper" and
-- "dynamic" are GHC's own forms, not C symbols; a leading '&' is address-of; and
-- a spec may carry an include header ("windows.h TerminateProcess"), whose
-- symbol is the last token.
foreignImportSites :: FilePath -> String -> [(FilePath, Int, String)]
foreignImportSites path source =
  [ (path, lineNo, sym)
  | (lineNo, raw) <- zip [1 ..] (lines source)
  , let line = filter (/= '\r') raw
  , not ("--" `isPrefixOf` dropWhile isSpace line)
  , "foreign import " `isInfixOf` line
  , Just spec <- [firstQuoted line]
  , let sym = lastToken (dropWhile (== '&') spec)
  , not (null sym)
  , sym /= "wrapper"
  , sym /= "dynamic"
  ]
  where
    firstQuoted s = case dropWhile (/= '"') s of
      ('"':rest) -> case break (== '"') rest of
        (inner, '"':_) -> Just inner
        _ -> Nothing
      _ -> Nothing
    lastToken s = case words s of
      [] -> ""
      ws -> last ws

-- Teleport-offer gate -------------------------------------------------------

-- A protocol-shaped, zero-coded Low-254 packet is injected through the same
-- dispatcher used by the receive loop.  This deliberately does not call
-- wireInstantMessage directly: dialog 22 becoming UI-visible is the contract.
teleportOfferSuite :: IO ()
teleportOfferSuite = do
  let ourAgent = testUuid 0x10
      ourSession = testUuid 0x20
      sender = testUuid 0x30
      senderSession = testUuid 0x40
      lureId = testUuid 0x50
      fromName = "AvatarName Resident"
      lureMessage = "Come join me at Tiki Lodge!"
      offerPacket = synthImprovedIM 101 sender senderSession ourAgent
        lureId fromName lureMessage 22
      acceptSeq = 3
      expectedAccept = BS.pack $ concat
        [ [0x40], packTestU32BE acceptSeq, [0]
        , [0xFF, 0xFF, 0x00, 0x47]
        , rawUuid ourAgent, rawUuid ourSession, rawUuid lureId
        , [0x04, 0x00, 0x00, 0x00]
        ]
      offerSeq = 4
      expectedStart = BS.pack $ concat
        [ [0x40], packTestU32BE offerSeq, [0]
        , [0xFF, 0xFF, 0x00, 0x46]
        , rawUuid ourAgent, rawUuid ourSession
        , [0x01, 0x01, 0x00, 0x01]
        , rawUuid sender
        ]
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  logRef <- newIORef ([] :: [String])
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
          Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
            Socket.close $ \sock -> do
    Socket.bind receiver
      (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    receiverAddress <- Socket.getSocketName receiver
    Socket.connect sock receiverAddress
    cfg <- newUdpConfig sock ourAgent ourSession 0 terrain
    let recordLog line = modifyIORef' logRef (line :)
    writeIORef (ucOnIM cfg) $ \fromId name msg dialog transactionId ->
      wireInstantMessage guiState recordLog recordLog
        (uuidBytes fromId) (uuidBytes transactionId)
        (uuidToString fromId) name msg dialog
    handlePacket cfg offerPacket

    pending <- readIORef (gsPendingNotifs guiState)
    case pending of
      [notification] -> do
        gateAssert "tp.offer.pending-type"
          (pnType notification == PendingTPOffer)
        gateAssert "tp.offer.sender-name"
          (pnSenderName notification == T.pack fromName)
        gateAssert "tp.offer.message"
          (pnMessage notification == T.pack lureMessage)
        gateAssert "tp.offer.sender-id"
          (pnSenderData notification == uuidBytes sender)
        gateAssert "tp.offer.lure-id"
          (pnSessionData notification == uuidBytes lureId)
      _ -> gateAssert "tp.offer.packet-did-not-create-one-persistent-notification" False

    ui <- renderNotificationModal guiState
    gateAssert "tp.offer.modal-window"
      (BeginWindowClose 2101 "Teleport Offer##hs_notif_modal" `elem` ui)
    gateAssert "tp.offer.modal-centered-on-appearance"
      (CenterWindowOnAppearance `elem` ui
        && let centeredRaw = cmdToRaw CenterWindowOnAppearance
           in crType centeredRaw == uiSetWindowPos
              && crF centeredRaw == (0, 0, 0, 1))
    gateAssert "tp.offer.modal-accept"
      (ColorButton 11900 "Teleport" 0.2 0.8 1.0 `elem` ui)
    gateAssert "tp.offer.modal-decline"
      (ColorButton 11901 "Decline" 0.7 0.2 0.2 `elem` ui)

    -- Negative control: an unknown dialog must be diagnosed and must not
    -- create another actionable notification.
    handlePacket cfg $ synthImprovedIM 102 sender senderSession ourAgent
      lureId fromName "unknown control" 27
    afterNegative <- readIORef (gsPendingNotifs guiState)
    logs <- readIORef logRef
    gateAssert "tp.offer.negative-control-mutated-ui" (length afterNegative == 1)
    gateAssert "tp.offer.negative-control-not-diagnosed"
      (any ("[IM] Unhandled dialog=27" `isInfixOf`) logs)

    -- Drive the rendered accept widget through the production event handler and
    -- real UDP sender.  The independent expected fixture makes this fail if the
    -- dialog was dropped, the wrong transaction ID was retained, the button was
    -- miswired, or TeleportLureRequest bytes drift.
    let acceptActions = ViewerActions
          { vaAcceptTeleportOffer = sendTeleportLureRequest cfg }
    handleUIEvents guiState acceptActions "Gate" "Resident" [ButtonClicked 11900]
    actualAccept <- timeout 2000000 (SocketBS.recv receiver 2048)
    gateAssert "tp.offer.accept-wire-bytes" (actualAccept == Just expectedAccept)
    afterAccept <- readIORef (gsPendingNotifs guiState)
    gateAssert "tp.offer.accept-did-not-dismiss-modal" (null afterAccept)

    -- Exercise the production outbound sender too: it must put StartLure Low
    -- #70 on the simulator socket, never peer-directed ImprovedIM dialog 22.
    sendTeleportOffer cfg sender ""
    actualStart <- timeout 2000000 (SocketBS.recv receiver 2048)
    gateAssert "tp.offer.start-lure-wire-bytes" (actualStart == Just expectedStart)

  -- EQG can carry the same lure dialog.  It must converge on the identical
  -- persistent notification path instead of being misfiled as group chat.
  eqgState <- newGUIStateWith PanelSpec.defaultPanelState
  wireChatterBoxInvitation eqgState (const (pure ()))
    (uuidToString lureId) (uuidToString sender) fromName lureMessage 22
  eqgPending <- readIORef (gsPendingNotifs eqgState)
  gateAssert "tp.offer.eqg-route"
    (case eqgPending of
       [notification] -> pnType notification == PendingTPOffer
                      && pnSessionData notification == uuidBytes lureId
       _ -> False)
  putStrLn "TP_OFFER_GATE PASS udp=Low254/dialog22 ui=persistent+modal accept=Low71/VIA_LURE offer=Low70 eqg=PASS negative=dialog27"

-- Group chat line gate ------------------------------------------------------

-- [GROUP-BYTE] A line typed in a group's chat, as it goes out.  The expected bytes are written out from Linden's
-- message template (Low 254); the last field, the bucket, is one zero byte in Linden's viewer (release 26.4,
-- indra/llmessage/llinstantmessage.cpp:46).  We sent that field empty, and the grid refused six lines of six ("generic",
-- live 2026-12-22).  A group notice (32) had the byte already.  A one-to-one line (0) keeps the empty field: it arrives.
groupLineSuite :: IO ()
groupLineSuite = do
  let ourAgent = testUuid 0x10
      ourSession = testUuid 0x20
      club = testUuid 0x30
      zeros n = replicate n 0 :: [Word8]
      withNul s = BS.unpack (BSC.pack s) ++ [0]
      -- Without the four bytes of the sequence number.
      expected kind number bucket = BS.pack $ concat
        [ [0x40], [0], [0xFF, 0xFF, 0x00, 0xFE]
        , rawUuid ourAgent, rawUuid ourSession
        , [0], rawUuid club, zeros 4, zeros 16, zeros 12   -- from a group: no; to; no estate, region, position
        , [0, kind], number, zeros 4                       -- online; the kind of message; the chat's ID; no time
        , [14], withNul "Gate Resident"
        , [13, 0], withNul "Good evening"
        , bucket ]
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
          Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
            Socket.close $ \sock -> do
    Socket.bind receiver
      (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.getSocketName receiver >>= Socket.connect sock
    cfg <- newUdpConfig sock ourAgent ourSession 0 terrain
    forM_ [ ("group-line", 17, [1, 0, 0]), ("group-notice", 32, [1, 0, 0]), ("one-to-one-line", 0, [0, 0]) ] $
      \(what, kind, bucket) -> do
        sendInstantMessage cfg club club "Gate Resident" "Good evening" (fromIntegral kind)
        sent <- fmap (\p -> BS.take 1 p <> BS.drop 5 p) <$> timeout 2000000 (SocketBS.recv receiver 2048)
        gateAssert ("group.wire-bytes-" ++ what ++ ": the end " ++ show ((\p -> BS.unpack (BS.drop (BS.length p - 4) p)) <$> sent))
          (sent == Just (expected kind (if kind == 0 then zipWith xor (rawUuid ourAgent) (rawUuid club) else rawUuid club) bucket))

-- [TALK-NO] The number (the ID field) of a message between two people, read back from the wire.  The rule is written out
-- here again from Linden's viewer 6ecec63, indra/newview/llimview.cpp:2343 (computeSessionID), and a message is filed
-- there under the number it carries (:3291).  So the number must be the same in both directions and another one for
-- every pair.  Our own side files by the sender, whatever the number says: the last two rows hold it to that.
talkNumberSuite :: IO ()
talkNumberSuite = do
  let (ada, bo, cy, given) = (testUuid 0x31, testUuid 0x52, testUuid 0x93, testUuid 0xA7)
      whole = Just . BS.pack
      udp = Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol
  terrain <- newTerrainState
  bracket udp Socket.close $ \receiver -> bracket udp Socket.close $ \sock -> do
    Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.getSocketName receiver >>= Socket.connect sock
    let -- The 16 bytes behind the kind: 10 of header, 32 of sender and session, 51 of the message's own fields.
        number from to kind = do
          cfg <- newUdpConfig sock from (testUuid 0x20) 0 terrain
          sendInstantMessage cfg to given "Gate Resident" "Good evening" kind
          fmap (BS.take 16 . BS.drop 93) <$> timeout 2000000 (SocketBS.recv receiver 2048)
    forM_ [(0, "typed-line"), (20, "busy-answer"), (41, "typing"), (42, "typing-over")] $ \(kind, what) -> do
      there <- number ada bo kind
      back <- number bo ada kind
      gateAssert ("talk.one-number-both-ways-" ++ what ++ ": " ++ show (fmap BS.unpack there, fmap BS.unpack back))
        (there == back && there == whole (zipWith xor (rawUuid ada) (rawUuid bo)))
      fromAda <- number ada cy kind
      fromBo <- number bo cy kind
      gateAssert ("talk.two-senders-two-numbers-" ++ what) (fromAda /= fromBo)
      self <- number ada ada kind
      gateAssert ("talk.to-yourself-" ++ what) (self == whole (rawUuid ada))
    others <- forM [4, 5, 6, 10, 11, 15, 17, 18, 24, 32, 35, 36, 38] (number ada bo)
    gateAssert "talk.the-others-keep-the-number-they-were-given" (all (== whole (rawUuid given)) others)
    asked <- number ada bo 26
    gateAssert "talk.a-teleport-request-carries-none" (asked == whole (replicate 16 0))
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  sentRef <- newIORef ([] :: [(LLUUID, String)])
  let quiet _ = pure ()
      arrives who name text = wireInstantMessage gs quiet quiet (uuidBytes who) (uuidBytes given) (uuidToString who) name text 0
      actions = ViewerActions
        { vaSendIM = \to _ _ text _ -> modifyIORef' sentRef ((to, text) :)
        , vaSendTyping = \_ _ _ _ -> pure () }
  arrives ada "Gate Ada" "from Ada"
  arrives bo "Gate Bo" "from Bo"
  talks <- Map.map (map imText . toList . isMessages) <$> readIORef (gsIMSessions gs)
  gateAssert ("talk.one-odd-number-two-senders-two-conversations: " ++ show (Map.elems talks))
    (talks == Map.fromList [(uuidBytes ada, ["from Ada"]), (uuidBytes bo, ["from Bo"])])
  forM_ [ada, bo] $ \who -> do
    writeIORef (gsActiveIMTab gs) (Just (uuidBytes who))
    boxes <- (\ui -> [box | InputTextChat box _ _ <- ui]) <$> renderIM gs
    forM_ (take 1 boxes) $ \box -> setInputBuf 1001 "my answer" >> handleUIEvents gs actions "Gate" "Resident" [TextChanged box]
  answered <- reverse <$> readIORef sentRef
  gateAssert ("talk.the-answer-goes-to-the-open-conversation: " ++ show answered) (answered == [(ada, "my answer"), (bo, "my answer")])
  -- A line half typed in a group's box: nobody is told (Linden's viewer: llfloaterimsession.cpp:978).
  rooms <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled rooms) False
  typingRef <- newIORef ([] :: [Int])
  let club = uuidBytes (testUuid 0xC4)
      typingActions = ViewerActions { vaSendTyping = \_ _ _ state -> modifyIORef' typingRef (state :) }
  guiAddGroupIMMessage rooms club "Anna Lee" "Good evening" False
  guiAddGroupChatSession rooms club "Gate Club"
  clubBoxes <- (\ui -> [box | InputTextChat box _ _ <- ui]) <$> renderGroupChatPanel (const []) rooms
  forM_ clubBoxes (`setInputBuf` "hello every")
  writeIORef (gsGroupChatActiveTab rooms) (Just club)   -- a click on its tab; without it the old code was silent too
  handleTypingIndicators rooms typingActions "Gate Resident"
  told <- readIORef typingRef
  gateAssert ("talk.no-typing-notice-to-a-group: " ++ show (length clubBoxes, told)) (length clubBoxes == 1 && null told)

-- [BUSY-ONCE] Two people in busy mode, each with a whole GUI state; what one of them sends arrives at the other through the
-- real arrival code.  Rule: Linden's viewer 6ecec63 (llimprocessing.cpp:541-567; llagent.cpp:1627 for the switch).
-- Before, the answer was an ordinary message (kind 0) and went out every time, so the two never came to an end.
busyAnswerSuite :: IO ()
busyAnswerSuite = do
  let person n name = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        guiSetBusyMode gs True
        pure (testUuid n, name, gs)
      quiet _ = pure ()
      -- One message arrives; what goes back at once, as (text, kind).
      arrive (_, _, gs) (who, name, _) (text, kind) = do
        outRef <- newIORef ([] :: [(String, Int)])
        wireInstantMessage gs quiet quiet (uuidBytes who) (uuidBytes who) (uuidToString who) name text kind
        answerWhenBusy gs (\line k -> modifyIORef' outRef ((line, k) :)) (uuidBytes who) (uuidToString who) kind
        reverse <$> readIORef outRef
      -- To and fro until nobody answers; how many of the 40 messages allowed are left.
      volley left to from msgs
        | null msgs || left <= 0 = pure (left :: Int)
        | otherwise = mapM (arrive to from) msgs >>= volley (left - length msgs) from to . concat
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("busy." ++ what ++ ": " ++ show got) (got == want)
  ada@(_, _, adaGs) <- person 0x31 ("Gate Ada" :: String)
  bo@(boId, _, _) <- person 0x52 "Gate Bo"
  cy@(cyId, _, _) <- person 0x93 "Gate Cy"
  line <- T.unpack <$> readIORef (gsBusyMessage adaGs)
  volley 40 ada bo [("hello", 0)] >>= same "two-busy-people-come-to-an-end" 38
  arrive ada bo ("still there?", 0) >>= same "once-per-person" []
  arrive ada cy ("hello", 0) >>= same "of-the-kind-for-automatic-answers" [(line, 20)]
  guiSetBusyMode adaGs True
  forM [20, 19, 4, 17, 22, 26, 41, 42] (\kind -> arrive ada bo ("x", kind)) >>= same "only-for-a-person's-own-words" [] . concat
  arrive ada (LLUUID (BS.replicate 16 0), "Second Life", adaGs) ("maintenance", 0) >>= same "not-for-the-grid-itself" []
  modifyIORef' (gsMuted adaGs) (Set.insert (uuidToString cyId))
  arrive ada cy ("hello", 0) >>= same "nobody-on-the-block-list" []
  arrive ada bo ("hello again", 0) >>= same "switched-again-once-more" [(line, 20)]
  guiSetBusyMode adaGs False
  arrive ada bo ("and now?", 0) >>= same "not-busy-no-answer" []
  kept <- Map.keys <$> readIORef (gsIMSessions adaGs)
  same "every-line-is-shown" True (uuidBytes boId `elem` kept)

-- [LINK-END] A link that somebody writes ends where the link ends, not with the sentence around it.  In each line the
-- link stands between two bars; the line is said nearby without them, and read is what Chat draws: the link of the
-- button (its tooltip names it in full) and the words before and behind it.
linkEndSuite :: IO ()
linkEndSuite = do
  inventory <- newInventoryState
  let drawn line = do
        gs <- newGUIStateWith (Map.insert "Chat" True PanelSpec.defaultPanelState)
        writeIORef (gsChatLogEnabled gs) False
        guiAddChat gs "Bob Gate" (T.unpack line) 1
        cmds <- renderAllPanels gs (landmarksGateContext inventory)
        pure (T.concat (concat [ case cmd of
                                   Tooltip tip | Just link <- T.stripPrefix "Click to open: " tip -> ["|", link, "|"]
                                   UITextHang words' -> [words']
                                   _ -> []
                               | cmd <- cmds ]))
      linesSaid =
        [ "see |https://example.com/page|. It is new"
        , "see |https://example.com/page|, please"
        , "what about |https://example.com/page|?"
        , "go to |https://example.com/page|!!!"
        , "it is |https://example.com/page|: read it"
        , "wait |https://example.com/page|..."
        , "wait |https://example.com/page|\8230"
        , "(|https://example.com/page|)"
        , "look (|https://example.com/page|), it is new"
        , "[|https://example.com/page|]"
        , "'|https://example.com/page|'"
        , "\171|https://example.com/page|\187"
        , "|https://example.com/page|\160is good"
        , "come |secondlife://Gate/128/128/30|, now"
        , "(|https://example.com/wiki/Foo_(bar)|)"
          -- These end as they are written, and did before.
        , "|https://example.com/wiki/Foo_(bar)| is a page"
        , "|https://example.com/a.b?x=1,2&y=(3)#top| too"
        , "|https://example.com/ab-cd_ef-_|"
        , "|https://example.com/| and |http://example.com|"
        ]
  wrong <- concat <$> mapM (\line -> do
    got <- drawn (T.filter (/= '|') line)
    pure [ line <> " -> " <> got | not (line `T.isInfixOf` got) ]) linesSaid
  gateAssert ("linkend.the-link-alone-is-the-link: " ++ show (length wrong) ++ " of " ++ show (length linesSaid)
              ++ " wrong: " ++ T.unpack (T.intercalate " ; " wrong)) (null wrong)

-- [LINK-SEARCH] Each drawing of Chat looks for links in the last 100 lines, that of a conversation in the last 200.
-- One very long line shows how the time grows with the length: its link is found at once, or not within a second.
-- The two printed numbers are for the reader: what a full Chat costs per drawing.
linkSearchSuite :: IO ()
linkSearchSuite = do
  inventory <- newInventoryState
  let links cmds = length [ () | Tooltip tip <- cmds, "Click to open: " `T.isPrefixOf` tip ]
      chatWith :: [String] -> IO (IO Int)
      chatWith texts = do
        gs <- newGUIStateWith (Map.insert "Chat" True PanelSpec.defaultPanelState)
        writeIORef (gsChatLogEnabled gs) False
        mapM_ (\text -> guiAddChat gs "Bob Gate" text 1) texts
        pure (do cmds <- renderAllPanels gs (landmarksGateContext inventory)
                 pure $! links cmds)
      letters n = take n (cycle "the shop is open, come and look around; ") ++ " https://example.com/page"
      perDrawing look = do
        start <- getMonotonicTime
        found <- mapM (const look) [1 .. 10 :: Int]
        end <- sum found `seq` getMonotonicTime
        pure (show (fromIntegral (round ((end - start) * 10000) :: Int) / 100 :: Double) ++ " ms")
  ordinary <- chatWith (replicate 100 (letters 60)) >>= perDrawing
  full <- chatWith (replicate 100 (letters 1000)) >>= perDrawing
  putStrLn ("LINK_SEARCH_GATE one drawing with Chat open: 100 lines of 60 letters " ++ ordinary
            ++ ", 100 lines of 1000 letters " ++ full)
  long <- chatWith [letters 300000]
  got <- timeout 1000000 long
  gateAssert ("linksearch.a-long-line-costs-no-time: " ++ show got) (got == Just 1)

-- [CHAT-NEWS] With Chat closed (a new user's screen) nothing said that something had been written there: the number on
-- its button was the constant 0.  One line arrives through the real arrival code; the button is read from the whole
-- picture, before and after.
chatNewsSuite :: IO ()
chatNewsSuite = do
  inventory <- newInventoryState
  let bob = testUuid 0x20
      box = testUuid 0x40
      quiet _ = pure ()
      person gs = wireChat gs quiet (uuidToString bob) "Bob Gate" 1 1 "hello, are you new here?"
      message who name line kind gs =
        wireInstantMessage gs quiet quiet (uuidBytes who) (uuidBytes who) (uuidToString who) name line kind
      button cmds = [ fst (T.breakOn "##" label) | ButtonToolbar 7020 label _ <- cmds ] ++ [ "glows: " <> label | ColorButton 7020 label _ _ _ <- cmds ]
      screen = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        pure (gs, button <$> renderAllPanels gs (landmarksGateContext inventory))
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("chatnews." ++ what ++ ": " ++ show got) (got == want)
  forM_ [ ("a-person-nearby", person)
        , ("an-object's-message", message box "Rental Box" "Your rent ends tomorrow" 19)
        , ("a-message-box", message box "Second Life" "Your object has been returned to you" 1)
        , ("a-declined-teleport-offer", message bob "Bob Gate" "" 24) ] $ \(what, arrives) -> do
    (gs, look) <- screen
    look >>= same ("nothing-before-" ++ what) ["Chat"]
    arrives gs
    look >>= same what ["Chat(1)"]
  (gs, look) <- screen
  let chatOpen yes = modifyIORef' (gsPanelOpen gs) (Map.insert "Chat" yes)
  person gs
  chatOpen True
  look >>= same "read-once-Chat-is-open" ["Chat"]
  person gs
  chatOpen False
  look >>= same "seen-in-the-open-Chat" ["Chat"]
  writeIORef (gsChatOverlay gs) True
  person gs
  _ <- look
  writeIORef (gsChatOverlay gs) False
  look >>= same "seen-in-the-chat-bar" ["Chat"]
  guiAddChat gs "(me)" "hello" 1
  guiAddChat gs "[Friends]" "Bob Gate is now online" 0
  look >>= same "our-own-lines-are-no-news" ["Chat"]
  mapM_ (const (guiChatNews gs)) [1 .. 120 :: Int]
  look >>= same "two-digits-at-most" ["Chat(99+)"]

-- [CHANNEL] What goes out for one typed line, as (chat type, channel, text): 1 = say, channel 0 = everybody nearby.
channelNumberSuite :: IO ()
channelNumberSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  saidRef <- newIORef ([] :: [(Int, Int, String)])
  writeIORef (gsOurAgentId gs) (uuidToString (testUuid 0x01))
  -- A channel below 0 goes as the answer to a script's box, from ourselves: written here with -1 for the chat type.
  let actions = ViewerActions
        { vaSendChat = \kind channel line -> modifyIORef' saidRef ((kind, channel, line) :)
        , vaScriptDialogReply = \who channel place line ->
            modifyIORef' saidRef ((if who == testUuid 0x01 && place == 0 then -1 else -2, channel, line) :) }
  wrong <- fmap concat $ forM
        [ ("/1 menu", (1, 1, "menu"))
        , ("/1menu", (1, 1, "menu"))
        , ("/7open", (1, 7, "open"))
        , ("/42,on", (1, 42, ",on"))
        , ("/4294967296x", (1, 2147483647, "x"))   -- cut to 32 bits it was channel 0, aloud
        , ("/99999999999999999999999 x", (1, 2147483647, "x"))
        , ("/-5 menu", (-1, -5, "menu"))
        , ("/-5menu", (-1, -5, "menu"))
        , ("/-", (1, 0, "/-"))
        , ("/--5 x", (1, 0, "/--5 x"))
        , ("hello", (1, 0, "hello"))
        , ("/me waves", (1, 0, "/me waves")) ] $ \(typed, want) -> do
    writeIORef saidRef []
    handleChatInput gs actions "Gate Resident" typed
    said <- readIORef saidRef
    pure [ show typed ++ " went out as " ++ show said | said /= [want] ]
  gateAssert ("channel.typed: " ++ intercalate "; " wrong) (null wrong)

-- [DEAD-SET] Five settings do nothing yet (Away Mode, Auto-AFK, Chat Font Scale, Max Bandwidth, Auto-decline Object
-- Inventory), so no window offers them.
deadSettingsSuite :: IO ()
deadSettingsSuite = do
  inventory <- newInventoryState
  gs <- newGUIStateWith (foldr (`Map.insert` True) PanelSpec.defaultPanelState ["Preferences", "QuickActions"])
  writeIORef (gsChatLogEnabled gs) False
  writeIORef (gsCommandsOpen gs) True
  pictures <- forM [0 .. 6] $ \tab -> do
    writeIORef (gsPrefsActiveTab gs) tab
    T.pack . show <$> renderAllPanels gs (landmarksGateContext inventory)
  let shown word = any (T.isInfixOf (T.pack word)) pictures
      -- One row that stays, for each place a dead one was taken from: Chat, Privacy, Network, Quick Actions, the commands.
      kept = ["Auto-log Chat to File", "Auto-respond to IMs when enabled", "Auto-decline Group Invitations", "Disk Cache:", "Toggle busy mode (auto-respond", "/busy"]
      dead = ["Away Mode", "Toggle away mode", "Auto-AFK", "Chat Font Scale", "Max Bandwidth", "Auto-decline Object", "/away", "/autoafk"]
  gateAssert ("deadset.control, not drawn: " ++ show (filter (not . shown) kept)) (all shown kept)
  gateAssert ("deadset.still-offered: " ++ show (filter shown dead)) (not (any shown dead))

-- [INV-ASIDE] A small server on 127.0.0.1 plays the inventory server: 40 empty folders.  In the second run it answers 500 to
-- every request that names the dead folder (the lowest id).  Before, the loader asked for the same first eight for ever.
-- notifyInventoryCapChanged wakes the loader from its pauses, as a teleport does, so the suite does not wait for them.
inventoryAsideSuite :: IO ()
inventoryAsideSuite = Socket.withSocketsDo $ do
  let dead = fixtureUuid '1' 1
      good = [ fixtureUuid '4' i | i <- [1 .. 39] ]
      changed = take 9 good
      httpReply :: String -> String -> BS.ByteString
      httpReply status body = BSC.pack
        ("HTTP/1.1 " ++ status ++ "\r\nContent-Type: application/llsd+xml\r\nContent-Length: " ++ show (length body)
          ++ "\r\nConnection: close\r\n\r\n" ++ body)
      listing :: [String] -> [String] -> BS.ByteString
      listing answered refused = httpReply "200 OK"
        ("<llsd><map><key>folders</key><array>"
          ++ concat [ "<map><key>folder_id</key><uuid>" ++ f ++ "</uuid><key>categories</key><array /><key>items</key><array /></map>"
                    | f <- answered ]
          ++ "</array><key>bad_folders</key><array>" ++ concat [ "<uuid>" ++ f ++ "</uuid>" | f <- refused ]
          ++ "</array></map></llsd>")
      listenHere :: IO Socket.Socket
      listenHere = do
        listener <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        Socket.bind listener (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.listen listener 5
        pure listener
      waitUntil :: Double -> IO Bool -> IO ()
      waitUntil deadline done = do
        yes <- done
        now <- getMonotonicTime
        unless (yes || now > deadline) (notifyInventoryCapChanged >> threadDelay 20000 >> waitUntil deadline done)
      -- One background load, then a report that ten folders changed, the dead one among them.
      -- Result: (other folders loaded, the load said "complete", folders named as silent, changed folders read again)
      load :: Bool -> IO (Int, Bool, [String], Int)
      load fails = do
        inv <- newInventoryState
        done <- newIORef False
        answeredRef <- newIORef Set.empty
        let serve :: Socket.Socket -> IO ()
            serve listener = do
              (conn, _) <- Socket.accept listener
              let answerOne :: IO ()
                  answerOne = do
                    request <- receiveHTTPRequest conn
                    let asked = [ f | f <- dead : good, BSC.pack f `BS.isInfixOf` request ]
                    if fails && dead `elem` asked
                      then SocketBS.sendAll conn (httpReply "500 Internal Server Error" "")
                      else do
                        modifyIORef' answeredRef (Set.union (Set.fromList asked))
                        SocketBS.sendAll conn (listing (filter (/= dead) asked) (filter (== dead) asked))
              _ <- try answerOne :: IO (Either SomeException ())
              Socket.close conn
              serve listener
        writeIORef (invNodes inv) (Map.singleton fixtureNullUuid [ InvEntryFolder ("Box " ++ f) f (-1) | f <- dead : good ])
        bracket listenHere Socket.close $ \listener -> do
          address <- Socket.getSocketName listener
          port <- case address of
            Socket.SockAddrInet value _ -> pure value
            _ -> throwIO (GateFailure "loopback server did not bind IPv4")
          let untilClosed :: IO (Either SomeException ())
              untilClosed = try (serve listener)   -- closing the listener ends the thread (its accept fails)
          _ <- forkIO (untilClosed >> pure ())
          writeIORef (invFetchCapUrl inv) ("http://127.0.0.1:" ++ show port ++ "/inventory")
          startInventoryPreload inv (testUuid 0x30) (writeIORef done True)
          start <- getMonotonicTime
          waitUntil (start + 10) $ do
            loaded <- readIORef (invFetched inv)
            silent <- readIORef (invNoAnswer inv)
            finished <- readIORef done
            pure (Set.fromList good `Set.isSubsetOf` loaded && (finished || not (Map.null silent)))
          loaded <- readIORef (invFetched inv)
          silent <- Map.elems <$> readIORef (invNoAnswer inv)
          finished <- readIORef done
          writeIORef answeredRef Set.empty
          notifyInventoryDirty (dead : changed)
          again <- getMonotonicTime
          waitUntil (again + 10) (Set.isSubsetOf (Set.fromList changed) <$> readIORef answeredRef)
          reread <- readIORef answeredRef
          writeIORef (invFetchCapUrl inv) ""   -- no address any more: the worker sleeps for the rest of the gate
          pure (length (filter (`Set.member` loaded) good), finished, silent, length (filter (`Set.member` reread) changed))
  refused <- load False
  gateAssert "invaside.the-pause-is-30-seconds-at-most" (map preloadPauseS [1, 2, 3, 4, 5, 6, 40] == [0, 4, 8, 16, 30, 30, 30])
  gateAssert ("invaside.a-folder-refused-by-name-holds-nothing-up: " ++ show refused) (refused == (39, True, [], 9))
  silent <- load True
  installInventoryHooks (\_ -> pure ()) (pure ())
  gateAssert ("invaside.a-folder-without-an-answer-holds-nothing-up: " ++ show silent) (silent == (39, False, ["Box " ++ dead], 9))

-- [IM-CLOSED] Bob's tab, and a group's, is the one looked at last; then the Messages window is closed by its X.  A line
-- that comes now is unread.  Eve, whose tab was not looked at, is the control.
messagesClosedSuite :: IO ()
messagesClosedSuite = do
  inventory <- newInventoryState
  let (bob, eve, club) = (testUuid 0x20, testUuid 0x40, testUuid 0x60)
      quiet _ = pure ()
      fresh = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        pure gs
      -- As the receive thread hands it over: 0 = a person's line, 17 = a group's.
      hears gs session who name kind =
        wireInstantMessage gs quiet quiet (uuidBytes who) (uuidBytes session) (uuidToString who) name "are you there?" kind
      unread gs key = maybe (-1) isUnread . Map.lookup (uuidBytes key) <$> readIORef (gsIMSessions gs)
      draw gs = renderAllPanels gs (landmarksGateContext inventory)
      button gs = (\cmds -> [ label | ColorButton 7023 label _ _ _ <- cmds ] ++ [ label | ButtonToolbar 7023 label _ <- cmds ]) <$> draw gs
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("imclosed." ++ what ++ ": " ++ show got) (got == want)
      lookThenClose gs = draw gs >> processUIEvents gs [ButtonClicked 2009]
  gs <- fresh
  guiOpenIMSession gs (uuidBytes bob) "Bob Gate"
  _ <- draw gs
  hears gs bob bob "Bob Gate" 0
  unread gs bob >>= same "read-while-the-window-is-open" 0
  lookThenClose gs
  hears gs eve eve "Eve Gate" 0
  button gs >>= same "control-somebody-else" ["IMs(1)"]
  hears gs bob bob "Bob Gate" 0
  unread gs bob >>= same "the-last-person" 1
  button gs >>= same "the-button-counts-both" ["IMs(2)"]
  gs2 <- fresh
  guiOpenGroupIMSession gs2 (uuidBytes club) "Gate Club"
  lookThenClose gs2
  hears gs2 club eve "Eve Gate" 17
  unread gs2 club >>= same "the-last-group" 1

-- [POPOUT-STAYS] Bob's conversation is popped out, then Messages is closed by its X.  His window stays, with what he
-- writes, his own text box and buttons that are his: a second conversation stands before his in the list.  His window's
-- X puts it back into Messages; then nothing of it is on the screen.
popOutStaysSuite :: IO ()
popOutStaysSuite = do
  inventory <- newInventoryState
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  let (ann, bob) = (uuidBytes (testUuid 0x10), uuidBytes (testUuid 0x20))
      quiet _ = pure ()
      hears line = wireInstantMessage gs quiet quiet bob bob (uuidToString (testUuid 0x20)) "Bob Gate" line 0
      draw = renderAllPanels gs (landmarksGateContext inventory)
      -- The windows of conversations: their close button, the words in them and their text boxes.
      windows cmds = [ (closeId, [ said | UITextHang said <- body ], [ box | InputTextChat box _ _ <- body ])
                     | (closeId, body) <- popped cmds ]
      popped cmds = case break isPopOut cmds of
        (_, BeginWindowClose closeId _ : rest) -> let (body, more) = break (== EndWindow) rest in (closeId, body) : popped more
        _ -> []
      isPopOut cmd = case cmd of
        BeginWindowClose _ title -> "###im_" `T.isInfixOf` title
        _ -> False
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("popout." ++ what ++ ": " ++ show got) (got == want)
      bobsX = fromIntegral (WidgetIds.imButton 1 WidgetIds.IMClose) :: Word32   -- Ann has slot 0
  guiOpenIMSession gs ann "Ann Gate"
  guiOpenIMSession gs bob "Bob Gate"
  hears "are you there?"
  _ <- draw
  modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = True }) bob)
  before <- windows <$> draw
  same "control-with-Messages-open" [(bobsX, ["are you there?"], 1)] [ (i, said, length boxes) | (i, said, boxes) <- before ]
  processUIEvents gs [ButtonClicked 2009]
  isOpen <- Map.lookup "IM" <$> readIORef (gsPanelOpen gs)
  same "Messages-is-closed" (Just False) isOpen
  after <- windows <$> draw
  same "the-window-stays" before after
  hears "hello?"
  windows <$> draw >>= same "with-what-comes-next" [ (i, said ++ ["hello?"], boxes) | (i, said, boxes) <- before ]
  handleUIEvents gs ViewerActions {} "Gate" "Resident" [ButtonClicked bobsX]
  windows <$> draw >>= same "its-X-puts-it-back" []

-- [POPOUT-STAYS] What is written into a popped-out conversation is in view: no toast, no number, and a group's window does
-- not jump to its end under somebody who reads further up.  Ann, who is not popped out, is the control.
popOutSeenSuite :: IO ()
popOutSeenSuite = do
  inventory <- newInventoryState
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  let (ann, bob, club) = (testUuid 0x10, testUuid 0x20, testUuid 0x60)
      quiet _ = pure ()
      hears who talk name kind =
        wireInstantMessage gs quiet quiet (uuidBytes who) (uuidBytes talk) (uuidToString who) name "hello?" kind
      popOut key = modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = True }) (uuidBytes key))
      -- The unread number, whether the window goes to its end, and how many toasts there have been.
      after key = do
        talk <- Map.lookup (uuidBytes key) <$> readIORef (gsIMSessions gs)
        toasts <- readIORef (gsToasts gs)
        pure (fmap isUnread talk, fmap isScrollBottom talk, length toasts)
  guiOpenIMSession gs (uuidBytes bob) "Bob Gate"
  guiOpenGroupIMSession gs (uuidBytes club) "Gate Club"
  guiOpenIMSession gs (uuidBytes ann) "Ann Gate"
  mapM_ popOut [bob, club]
  _ <- renderAllPanels gs (landmarksGateContext inventory)
  processUIEvents gs [ButtonClicked 2009]
  hears bob bob "Bob Gate" 0
  person <- after bob
  hears ann club "Ann Gate" 17
  clubTalk <- after club
  hears ann ann "Ann Gate" 0
  control <- after ann
  gateAssert ("popoutseen.a-person " ++ show person ++ ", a-group " ++ show clubTalk ++ ", control " ++ show control)
    ((person, clubTalk, control) == ((Just 0, Just False, 0), (Just 0, Just False, 0), (Just 1, Just True, 1)))

-- [IM-X] The row under a conversation's tab had an X that did nothing (the pop-out's button).
-- In the pop-out it does something: the conversation goes back into the window and is kept.
messagesXSuite :: IO ()
messagesXSuite = do
  inventory <- newInventoryState
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  let bob = uuidBytes (testUuid 0x20)
      buttons = (\cmds -> [ (i, label) | (i, label) <- [ (i, l) | Button i l <- cmds ] ++ [ (i, l) | ButtonWrap i l <- cmds ]
                          , Just (_, WidgetIds.IMClose) <- [WidgetIds.imButtonAt (fromIntegral i)] ]) <$> renderAllPanels gs (landmarksGateContext inventory)
      popped = maybe (error "imx: the conversation is gone") isWindowOpen . Map.lookup bob <$> readIORef (gsIMSessions gs)
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("imx." ++ what ++ ": " ++ show got) (got == want)
  guiOpenIMSession gs bob "Bob Gate"
  modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = False }) bob)
  _ <- buttons
  buttons >>= same "no-button-without-effect-in-the-window" []
  modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = True }) bob)
  out <- buttons
  same "the-pop-out-keeps-its-buttons" ["Dock back here", "X"] (sort (map snd out))
  handleUIEvents gs ViewerActions {} "Gate" "Resident" [ButtonClicked i | (i, "X") <- out]
  popped >>= same "the-pop-out's-X-puts-it-back" False

-- [GROUP-BLOCKED] A line in a group chat that we are not in yet comes as an invitation, and that way never asked the block
-- list: a blocked person's line made a conversation, an unread number and a toast. In a chat we are in, it was dropped.
groupBlockedSuite :: IO ()
groupBlockedSuite = do
  let (ann, bob) = (uuidToString (testUuid 0x10), uuidToString (testUuid 0x20))
      hears blocked from = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        writeIORef (gsMuted gs) (Set.fromList blocked)
        wireChatterBoxInvitation gs (const (pure ())) (uuidToString (testUuid 0x40)) from "Ann Gate" "hello all" 17
        talks <- Map.elems <$> readIORef (gsIMSessions gs)
        toasts <- length <$> readIORef (gsToasts gs)
        pure (length talks, sum (map isUnread talks), toasts)
      same :: String -> (Int, Int, Int) -> (Int, Int, Int) -> IO ()
      same what want got = gateAssert ("group_blocked." ++ what ++ ": (conversations, unread, toasts) = " ++ show got) (got == want)
  hears [] ann >>= same "control-a-line-shows" (1, 1, 1)
  hears [ann] ann >>= same "a-blocked-person's-line-shows" (0, 0, 0)
  hears [ann] bob >>= same "somebody-else's-line-still-shows" (1, 1, 1)
  putStrLn "GROUP_BLOCKED_GATE PASS invitation: blocked person = no conversation, no unread number, no toast"

-- [IM-LOG-NAME] A line sent with "/im name text" or "/re text" went to the right person, but the log file it was written to
-- had OUR name, and "/re" after the tab was closed made a tab with our name, too.
imLogNameSuite :: IO ()
imLogNameSuite = withFreshDirectory "im-log-name" $ \dir -> forM_ ["/im Ann Gate hello", "/re hello"] $ \typed -> do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) True
  writeIORef (gsLastIMFrom gs) (Just (uuidBytes (testUuid 0x10), "Ann Gate"))
  writeIORef (gsNearby gs) [ NearbyAvatar { naUUID = T.pack (uuidToString (testUuid 0x10)), naName = "Ann Gate", naX = 0, naY = 0, naZ = 0 } ]
  sent <- newIORef []
  handleChatInput gs ViewerActions { vaSendIM = \who _ _ said _ -> modifyIORef' sent ((who, said) :) } "Our Name" typed
  titles <- map isPartnerName . Map.elems <$> readIORef (gsIMSessions gs)
  said <- readIORef sent
  let logs n = do
        names <- filter ("im_" `isPrefixOf`) <$> listDirectory dir
        if null names && n > (0 :: Int) then threadDelay 20000 >> logs (n - 1) else pure names
  files <- logs 100
  let got = (said, titles, map (take 12) files)
  gateAssert ("im_log_name." ++ takeWhile (/= ' ') (drop 1 typed) ++ ": (sent, tabs, log files) = " ++ show got)
    (got == ([(testUuid 0x10, "hello")], ["Ann Gate"], ["im_Ann Gate_"]))
  threadDelay 50000   -- the writer thread lets go of the file
  mapM_ (removeFile . (dir </>)) files

-- [IM-WHOSE] A conversation's button in Messages had the number band + place in the list, in bands of 100. From the 101st
-- conversation on it was another button of another conversation ("Profile" cleared somebody's messages, "Save" offered
-- somebody a teleport); below that, a conversation that came in between the drawing and the click moved every place
-- behind it. Here each button is found by its words among 101, 150 and 1,000 conversations, then a new conversation
-- enters in front of all and another one grows, then comes the click. What it did is read off the state, the actions and
-- the folder: once, on its own conversation, nothing else. The rows know no number, so they run on the old code, too.
imWhoseSuite :: IO ()
imWhoseSuite = withFreshDirectory "im-whose" $ \dir -> do
  let key :: Int -> BS.ByteString
      key n = BS.pack (fromIntegral (n `div` 256) : fromIntegral (n `mod` 256) : replicate 14 7)   -- in the order of n
      whose k = case BS.unpack k of { (a : b : _) -> fromIntegral a * 256 + fromIntegral b; _ -> -1 } :: Int
      nameOf n = "Person " <> T.pack (show n)
      room :: Int -> IO GUIState
      room count = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        guiAddIMMessage gs (key 1) (nameOf 1) "hello" False
        modifyIORef' (gsIMSessions gs) $ \one -> Map.fromList
          [ (key n, s { isPartnerName = nameOf n, isWindowOpen = False, isUnread = 0 }) | s <- take 1 (Map.elems one), n <- [1 .. count] ]
        writeIORef (gsNearby gs) [ NearbyAvatar { naUUID = T.pack (uuidToString (LLUUID (key n))), naName = nameOf n
                                                , naX = fromIntegral n, naY = 0, naZ = 0 } | n <- [1 .. count] ]
        pure gs
      -- Between a drawing and the click on it: a new conversation in front of all (whose = 0), and one that grows.
      somebodyWrites gs = do
        old <- readIORef (gsIMSessions gs)
        guiAddIMMessage gs (BS.pack (0 : 0 : replicate 14 (fromIntegral (200 - Map.size old `mod` 100)))) "New Person" "hi" False
        guiAddIMMessage gs (key 2) (nameOf 2) "more" False
      actions did = ViewerActions
        { vaRequestProfile = \who -> note did "profile" (whose (uuidBytes who))
        , vaSendIM = \who _ _ _ dialog -> note did ("sent " ++ show dialog) (whose (uuidBytes who))
        , vaOfferTeleport = \who _ -> note did "offered" (whose (uuidBytes who))
        , vaFocusCamera = \(x, _, _) -> note did "camera" (round x) }
      note did what n = modifyIORef' did ((what, n) :)
      -- One click, five frames after its drawing: (what it did, to whom).
      click :: GUIState -> UIEvent -> IO [(String, Int)]
      click gs event = do
        somebodyWrites gs
        did <- newIORef []
        before <- readIORef (gsIMSessions gs)
        active <- readIORef (gsActiveIMTab gs)
        processUIEvents gs [event]
        handleUIEvents gs (actions did) "Gate" "Resident" [event]
        now <- readIORef (gsIMSessions gs)
        activeNow <- readIORef (gsActiveIMTab gs)
        acted <- readIORef did
        pure $ acted ++ [ ("opened", whose k) | activeNow /= active, Just k <- [activeNow] ] ++ concat
          [ case Map.lookup k now of
              Nothing -> [("closed", whose k)]
              Just new -> [ ("cleared", whose k) | Seq.null (isMessages new), not (Seq.null (isMessages old)) ]
                       ++ [ ("popped", whose k) | isWindowOpen new, not (isWindowOpen old) ]
                       ++ [ ("docked", whose k) | isWindowOpen old, not (isWindowOpen new) ]
                       ++ [ ("muted", whose k) | isMuted new /= isMuted old ]
          | (k, old) <- Map.toList before ]
      saved = do   -- the writer thread's file; its name says whose it is
        let look n = do
              names <- filter ("chat_" `isPrefixOf`) <$> listDirectory dir
              if null names && n > (0 :: Int) then threadDelay 20000 >> look (n - 1) else pure names
        names <- look 100
        threadDelay 50000   -- the writer thread lets go of the file
        forM names $ \name -> removeFile (dir </> name) >> pure ("saved", maybe (-1) (read . takeWhile isDigit) (stripPrefix "chat_Person_" name))
      buttonsIn cmds = [ (i, l) | ButtonWrap i l <- cmds ] ++ [ (i, l) | Button i l <- cmds ] ++ [ (i, l) | TextButton i l _ _ _ <- cmds ]
      numbered label cmds = [ i | (i, l) <- buttonsIn cmds, fst (T.breakOn "##" l) == label ]
      inTheWindow = takeWhile (/= EndWindow)
      isPopOut cmd = case cmd of { BeginWindowClose _ title -> "###im_" `T.isInfixOf` title; _ -> False }
      ownWindow = inTheWindow . dropWhile (not . isPopOut)
      sizes = [ (101, [1, 2, 100, 101]), (150, [1, 6, 51, 100, 101, 106, 150]), (1000, [1, 101, 102, 106, 500, 501, 602, 603, 1000]) ]
      press label cmds = maybe (error ("im_whose.no-button: " ++ T.unpack label)) ButtonClicked (listToMaybe (numbered label cmds))
      -- (surface, button, what it must do, once)
      docked = [ ("Profile", "profile"), ("Pop Out", "popped"), ("Mute", "muted"), ("Request Teleport", "sent 26"), ("Offer Teleport", "offered"), ("Camera", "camera") ]
      floating = [ ("Request Teleport", "sent 26"), ("Offer Teleport", "offered"), ("Camera", "camera"), ("X", "docked") ]
  rows <- fmap concat $ forM [ (count, n) | (count, places) <- sizes, n <- places ] $ \(count, n) -> do
    let at active open = do
          gs <- room count
          writeIORef (gsActiveIMTab gs) (Just (key active))
          when open $ modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = True }) (key n))
          cmds <- renderIM gs
          pure (gs, cmds)
        other = if n == 3 then 4 else 3
        row what want got = ((T.unpack what, count, n), [(want, n)], got)
        -- "Clear" may ask first; the click that says yes is a second drawing's.
        clear gs part = do
          first <- click gs . press "Clear" . part =<< renderIM gs
          again <- numbered "Clear them" . part <$> renderIM gs
          more <- maybe (pure []) (click gs . ButtonClicked) (listToMaybe again)
          pure (first ++ more)
    inPanel <- forM docked $ \(label, want) -> do
      (gs, cmds) <- at n False
      row label want <$> click gs (press label (inTheWindow cmds))
    fileOf <- do
      (gs, cmds) <- at n False
      got <- click gs (press "Save" (inTheWindow cmds))
      row "Save" "saved" . (got ++) <$> saved
    cleared <- do { (gs, _) <- at n False; row "Clear" "cleared" <$> clear gs inTheWindow }
    named <- do { (gs, cmds) <- at n False; row "the name" "camera" <$> click gs (twice (press (nameOf n) (inTheWindow cmds))) }
    stub <- do { (gs, cmds) <- at n True; row "Dock back here" "docked" <$> click gs (press "Dock back here" (inTheWindow cmds)) }
    apart <- forM floating $ \(label, want) -> do
      (gs, cmds) <- at other True
      row ("own window: " <> label) want <$> click gs (press label (ownWindow cmds))
    apartClear <- do { (gs, _) <- at other True; row "own window: Clear" "cleared" <$> clear gs ownWindow }
    apartName <- do { (gs, cmds) <- at other True; row "own window: the name" "camera" <$> click gs (twice (press (nameOf n) (ownWindow cmds))) }
    apartX <- do { (gs, cmds) <- at other True; row "own window: its X" "docked" <$> click gs (head [ ButtonClicked i | c@(BeginWindowClose i _) <- cmds, isPopOut c ]) }
    let tabOf cmds = head [ i | TabItemClosable i label _ <- cmds, (nameOf n <> "###") `T.isPrefixOf` label ]
    tab <- do { (gs, cmds) <- at other False; row "the tab" "opened" <$> click gs (TabChanged (tabOf cmds) 0) }
    tabX <- do { (gs, cmds) <- at other False; row "the tab's X" "closed" <$> click gs (TabClosed (tabOf cmds)) }
    pure (inPanel ++ [fileOf, cleared, named, stub] ++ apart ++ [apartClear, apartName, apartX, tab, tabX])
  let wrong = [ (at, got) | (at, want, got) <- rows, got /= want ]
      labels = nub [ label | ((label, _, _), _, _) <- rows ]
  forM_ labels $ \label -> do
    let bad = [ ((count, n), got) | ((l, count, n), got) <- wrong, l == label ]
    unless (null bad) $ putStrLn ("  im_whose: " ++ show (length bad) ++ " of " ++ show (length [ () | ((l, _, _), _, _) <- rows, l == label ]) ++ " clicks on " ++ show label ++ " did something else, e.g. " ++ show (take 2 bad))
  gateAssert ("im_whose.acts-on-its-own: " ++ show (length wrong) ++ " of " ++ show (length rows) ++ " wrong, e.g. " ++ show (take 3 wrong)) (null wrong)
  -- "Mark All Read" had the number of place 50's "Mute".
  everybody <- room 150
  readAll <- click everybody (ButtonClicked 8950)
  gateAssert ("im_whose.mark-all-read-mutes-nobody: " ++ show readAll) (null readAll)
  -- A closed conversation's number is never another one's.
  one <- room 3
  writeIORef (gsActiveIMTab one) (Just (key 3))
  drawn <- inTheWindow <$> renderIM one
  _ <- click one (TabClosed (head [ i | TabItemClosable i label _ <- drawn, "Person 3###" `T.isPrefixOf` label ]))
  _ <- renderIM one
  late <- click one (press "Profile" drawn)
  gateAssert ("im_whose.late-click-on-a-closed-one: " ++ show late) (null late)
  -- "Clear" asks first, by name, and only its own question answers it.
  asks <- room 3
  writeIORef (gsActiveIMTab asks) (Just (key 1))
  first <- click asks . press "Clear" =<< renderIM asks
  question <- inTheWindow <$> renderIM asks
  let yes = press "Clear them" question
  gateAssert ("im_whose.clear-asks-first: " ++ show first) (null first && any (\c -> case c of { UIText t -> "Person 1?" `T.isInfixOf` t; _ -> False }) question)
  kept <- click asks (press "Keep them" question)
  afterNo <- inTheWindow <$> renderIM asks
  notAsked <- click asks yes
  gateAssert ("im_whose.keep-keeps: " ++ show (kept, notAsked)) (null kept && null notAsked && null (numbered "Clear them" afterNo))
  -- A conversation that is closed takes the question with it: when that person writes again, "Clear" stands there.
  let itsTab gs cmds = () <$ click gs (TabClosed (head [ i | TabItemClosable i label _ <- cmds, (nameOf 1 <> "###") `T.isPrefixOf` label ]))
      command gs _ = handleChatInput gs ViewerActions {} "Gate Resident" "/clearim"
      asking = not . null . numbered "Clear them"
  forM_ [("its-tab", itsTab), ("a-command", command)] $ \(how, close) -> do
    gs <- room 3
    writeIORef (gsActiveIMTab gs) (Just (key 1))
    _ <- click gs . press "Clear" =<< renderIM gs
    up <- inTheWindow <$> renderIM gs
    close gs up
    guiAddIMMessage gs (key 1) (nameOf 1) "me again" False
    writeIORef (gsActiveIMTab gs) (Just (key 1))
    back <- inTheWindow <$> renderIM gs
    gateAssert ("im_whose.closed-by-" ++ how ++ "-ends-the-question: " ++ show (asking up, asking back)) (asking up && not (asking back))
  putStrLn ("IM_WHOSE_GATE PASS clicks=" ++ show (length rows) ++ " conversations=101,150,1000 (each button acts on its own; Clear asks first)")
  where
    twice (ButtonClicked i) = ButtonDoubleClicked i
    twice event = event

-- [GROUP-TABS] The tabs of the Group Chat panel were numbered by their place. A group that came in and sorted in front of the
-- open one got its number: it was highlighted over the open one's messages and text box, a click on it was no news to the
-- engine, and a line meant for it went to the other group. The stand-in here keeps the highlight as ImGui does (by the text
-- behind "###") and reports a tab as the engine does (renderer_c_api.cpp, UI_TAB_ITEM: only a number that was not selected
-- in the last picture). The rows know no number.
groupTabsSuite :: IO ()
groupTabsSuite = do
  wrongRef <- newIORef ([] :: [String])
  countRef <- newIORef (0 :: Int)
  sentRef <- newIORef ([] :: [LLUUID])
  let key :: Int -> BS.ByteString
      key = uuidBytes . testUuid . fromIntegral   -- 1 to 240, in this order
      who k = Map.findWithDefault (-1) k (Map.fromList [ (key n, n) | n <- [1 .. 200] ])
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = do
        modifyIORef' countRef (+ 1)
        unless (got == want) $ modifyIORef' wrongRef ((what ++ ": " ++ show got ++ ", not " ++ show want) :)
      actions = ViewerActions
        { vaSendIM = \_ sess _ _ _ -> modifyIORef' sentRef (sess :)
        , vaSendTyping = \_ _ _ _ -> pure () }
      react gs events = processUIEvents gs events >> handleUIEvents gs actions "Gate" "Resident" events
      opens gs n name = do
        modifyIORef' (gsIMSessions gs) (Map.insert (key n) IMSession
          { isPartnerName = name, isMessages = Seq.empty, isScrollBottom = False, isUnread = 0, isGroup = True
          , isWindowOpen = False, isTyping = False, isOurTyping = False, isMuted = False })
        guiAddGroupChatSession gs (key n) name
      -- A panel, and what ImGui and the engine keep of its strip: the highlighted tab's identity, the number reported last.
      newPanel = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsChatLogEnabled gs) False
        look <- newIORef (Nothing :: Maybe Text, Nothing :: Maybe Word32)
        pure (gs, look)
      -- One picture, and the viewer's answer to it: (the highlighted group, the group whose messages are shown), its text
      -- box, the strip.
      picture (gs, look) = do
        cmds <- renderGroupChatPanel (const []) gs
        groups <- Map.keys <$> readIORef (gsIMSessions gs)   -- the strip has them in this order
        (chosen, reported) <- readIORef look
        let tab number label = (snd (T.breakOn "###" label), number)
            strip = [ tab number label | TabItem number label _ <- cmds ]
            forced = [ tab number label | TabItem number label True <- cmds ]
            lit = listToMaybe (forced ++ filter ((== chosen) . Just . fst) strip ++ strip)
        writeIORef look (fst <$> lit, snd <$> lit)
        react gs [ TabChanged number 0 | Just (_, number) <- [lit], Just number /= reported ]
        pure ( ( [ who g | (g, one) <- zip groups strip, Just one == lit ]
               , [ who g | BeginChild label _ _ _ <- cmds, g <- groups, label == guiConvChildLabel "##gc_msgs_" g ] )
             , [ box | InputTextChat box _ _ <- cmds ], strip )
      -- A click: ImGui highlights that tab in the next picture, and the engine reports it then.
      clickOn (_, look) (ident, _) = modifyIORef' look (\(_, reported) -> (Just ident, reported))
      -- Enter in the box on screen; the stand-in engine hands over the text of box 1001 (ffi_stubs.c). Who got the line?
      typed gs boxes = do
        setInputBuf 1001 "a line"
        react gs (map TextChanged boxes)
        map (who . uuidBytes) <$> atomicModifyIORef' sentRef (\s -> ([], s))
  forM_ [("two names", "Gate Owls", "Gate Choir"), ("the same name twice", "Gate Twins", "Gate Twins")] $ \(what, nameA, nameC) -> do
    view@(gs, look) <- newPanel
    let (late, c, a) = (0x51, 0x52, 0x53)   -- in this order in the strip
        row :: (Eq a, Show a) => String -> a -> a -> IO ()
        row step = same (what ++ ", " ++ step)
    opens gs a nameA
    _ <- picture view
    (_, _, alone) <- picture view
    opens gs c nameC
    (seen, boxes, strip) <- picture view
    row "another group came in front: highlighted + shown" ([a], [a]) seen
    row "the open group's tab is the same one" alone (drop 1 strip)
    typed gs boxes >>= row "a line goes to" [a]
    forM_ boxes $ \box -> setInputBuf box "half-typed"
    clickOn view (head strip)
    _ <- picture view
    (seenC, boxesC, _) <- picture view
    row "a click on the new tab: highlighted + shown" ([c], [c]) seenC
    mapM getInputBuf (boxesC ++ boxes) >>= row "half-typed text stays with its group" ["", "half-typed"]
    typed gs boxesC >>= row "a line after that click goes to" [c]
    -- The click on a tab arrives when a third group has come in front: the list on screen is up to five pictures old.
    (_, _, two) <- picture view
    let (ident, number) = last two
    opens gs late "Gate Late"
    writeIORef look (Just ident, Just number)
    react gs [TabChanged number 0]
    (seenA, _, _) <- picture view
    row "a click that arrives late: highlighted + shown" ([a], [a]) seenA
    -- The open one is closed in Messages.
    guiRemoveIMSession gs (key a)
    _ <- picture view
    (left, _, _) <- picture view
    row "the open one was closed: highlighted = shown" (fst left) (snd left)
  -- From the hundredth tab on a click did nothing.
  view@(gs, _) <- newPanel
  forM_ [1 .. 120] $ \n -> opens gs n ("Gate " <> T.pack (show n))
  _ <- picture view
  forM_ [1, 99, 100, 101, 120] $ \n -> do
    (_, _, strip) <- picture view
    clickOn view (strip !! (n - 1))
    _ <- picture view
    (seen, _, _) <- picture view
    same ("a click on tab " ++ show n ++ " of 120: highlighted + shown") ([n], [n]) seen
  wrong <- reverse <$> readIORef wrongRef
  count <- readIORef countRef
  forM_ wrong $ \text -> putStrLn ("  group_tabs: " ++ text)
  gateAssert ("group_tabs.the-highlighted-group-is-the-open-one: " ++ show (length wrong) ++ " of " ++ show count ++ " wrong, e.g. " ++ show (take 1 wrong)) (null wrong)
  putStrLn ("GROUP_TABS_GATE PASS rows=" ++ show count ++ " (highlighted = shown = who gets the line; also two groups of one name, 120 groups)")

-- [BARS-STAY] "/closeall" and the ready-made layouts closed the menu bar with the windows, and nothing brought it back.
barsStaySuite :: IO ()
barsStaySuite = withFreshDirectory "bars-stay" $ \_ -> do
  let bars = ["MenuBar", "StatsBar", "Toolbar"]
      openAfter typed start = do
        gs <- newGUIStateWith (foldr (`Map.insert` True) start ["Friends", "Inventory"])
        writeIORef (gsChatLogEnabled gs) False
        handleChatInput gs ViewerActions {} "Gate Resident" typed
        Map.keys . Map.filter id <$> readIORef (gsPanelOpen gs)
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = gateAssert ("barsstay." ++ what ++ ": " ++ show got) (got == want)
  openAfter "/closeall" PanelSpec.defaultPanelState >>= same "close-all" bars
  openAfter "/layout load minimal" PanelSpec.defaultPanelState >>= same "a-ready-made-layout" ("Chat" : bars)
  openAfter "/closeall" (Map.insert "Toolbar" False PanelSpec.defaultPanelState) >>= same "a-bar-that-was-hidden-stays-hidden" ["MenuBar", "StatsBar"]
  writeFile "gui_state.txt" "MenuBar=False\nToolbar=False\n"
  healed <- newGUIState
  shown <- (\m -> [ Map.lookup name m | name <- ["MenuBar", "Toolbar"] ]) <$> readIORef (gsPanelOpen healed)
  same "a-saved-closed-menu-bar-comes-back" "[Just True,Just False]" (show shown)

-- [TWIN-NAMES] Two buttons with one name in one place (a window, or a list in it) are ONE button for ImGui: the first one
-- drawn answers a mouse click, a click on the other does nothing at all.  The engine hands the text over as it is, so the
-- name is the whole text, also what stands behind "##".  Seen on the login screen (Edit and Remove of the second saved
-- account), under Teleport History once a landmark was used, for the second hidden object, in the dock manager, and in the
-- box of a script that has an "Ignore" of its own.
twinNamesSuite :: IO ()
twinNamesSuite = withFreshDirectory "twin-names" $ \_ -> do
  inventory <- newInventoryState
  wrongRef <- newIORef ([] :: [String])
  let -- (place, number, name) of every button, in the order drawn.
      drawn :: [UICmd] -> [([Text], Word32, Text)]
      drawn = go []
        where
          go _ [] = []
          go at (c : rest) = case c of
            BeginWindow t                  -> go [t] rest
            BeginWindowClose _ t           -> go [t] rest
            EndWindow                      -> go [] rest
            BeginChild t _ _ _             -> go (t : at) rest
            BeginChildSpaced t _ _ _ _     -> go (t : at) rest
            EndChild                       -> go (drop 1 at) rest
            Button i t                     -> (at, i, t) : go at rest
            ButtonWrap i t                 -> (at, i, t) : go at rest
            ButtonSized i t _ _            -> (at, i, t) : go at rest
            ColorButton i t _ _ _          -> (at, i, t) : go at rest
            ColorButtonSized i t _ _ _ _ _ -> (at, i, t) : go at rest
            _                              -> go at rest
      -- Does a mouse click on the button with this number reach it?
      answers :: [UICmd] -> Word32 -> Bool
      answers cmds i = case [ (at, t) | (at, j, t) <- drawn cmds, j == i ] of
        (at, t) : _ -> take 1 [ j | (at', j, t') <- drawn cmds, at' == at, t' == t ] == [i]
        []          -> False
      seen t = fst (T.breakOn "##" t)
      named :: Text -> [UICmd] -> [Word32]
      named name cmds = [ i | (_, i, t) <- drawn cmds, seen t == name ]
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = unless (want == got) $ modifyIORef' wrongRef ((what ++ " got " ++ show got) :)
      panelsWith open prepare = do
        gs <- newGUIStateWith (foldr (`Map.insert` True) PanelSpec.defaultPanelState open)
        writeIORef (gsChatLogEnabled gs) False
        () <- prepare gs
        pure (gs, renderAllPanels gs (landmarksGateContext inventory))
  -- The login screen, "Manage accounts".
  let account i name = LoginProfile
        { lpId = i, lpLabel = name, lpFirst = name, lpLast = "Resident"
        , lpPassword = "fixture-secret-not-logged", lpMfaTrusted = Nothing }
      store = LoginProfileStore
        { lpsSchema = loginProfileSchema, lpsLastUsed = Just (LastUsedProfile "main")
        , lpsProfiles = [account "main" "Main", account "alt" "Alt"] }
      manage = (initialLoginMenuModel 1920 1080 0 (Right store) (Left (CredentialLegacyNotFound [])) []) { lmScreen = ManageAccounts }
      page = renderLoginMenu manage
      click i = if answers page i then loginMenuActionForEvent manage (ButtonClicked i) else Nothing
  same "edit-reaches-each-account" [Just (ShowEditAccount "main"), Just (ShowEditAccount "alt")] (map click (named "Edit" page))
  same "remove-reaches-each-account" [Just (ShowRemoveConfirmation "main"), Just (ShowRemoveConfirmation "alt")]
    (map click (named "Remove" page))
  -- Landmarks: a place in Teleport History is picked, its Teleport works; then a landmark is clicked, and it works still.
  (gs, render) <- panelsWith ["Landmarks"] $ \g -> do
    writeIORef (gsServerLandmarks g) (serverLandmarksFrom "gate-lm-root" gateLandmarkNodes)
    writeIORef (gsOldLocalBookmarks g) []
    writeIORef (gsTeleportHistory g) (Seq.singleton (TeleportEntry "Alpha Isle" 10 20 30 "10:00"))
    writeIORef (wmsRegions (gsWorldMap g)) (Map.fromList [((1000, 1001), MapRegionInfo 1000 1001 "Alpha Isle" 0 0 0)])
  wentRef <- newIORef []
  let send i = handleUIEvents gs ViewerActions { vaTeleportToRegion = \h x y z -> modifyIORef' wentRef ((h, x, y, z) :) }
                 "Gate" "Resident" [ButtonClicked i]
      history = fromIntegral WidgetIds.tpHistTeleport
      clickHistory = do
        cmds <- render
        writeIORef wentRef []
        when (answers cmds history) (send history)
        readIORef wentRef
      alpha = [(gridToRegionHandle 1000 1001, 10, 20, 30)]
  _ <- render
  send 16300
  clickHistory >>= same "teleport-history" alpha
  send (fromIntegral WidgetIds.landmarkRowBase)
  isJust <$> readIORef (gsLandmarkPick gs) >>= same "a-landmark-is-picked" True
  clickHistory >>= same "teleport-history-with-a-landmark-picked" alpha
  -- Two hidden objects, two docked windows.
  (_, hidden) <- panelsWith ["Derender"] $ \g -> writeIORef (gsDerendered g) (Set.fromList [11, 12])
  (\cmds -> filter (answers cmds) (named "Show" cmds)) <$> hidden >>= same "show-each-hidden-object" [4100, 4101]
  (_, docks) <- panelsWith ["DockManager"] $ \g ->
    modifyIORef' (gsDockLayout g) (\dl -> dl { dlSlots = Map.fromList [(DockTL, "Ellie"), (DockBR, "IM")] })
  (\cmds -> filter (answers cmds) (named "Undock" cmds)) <$> docks >>= same "undock-each" [25001, 25004]
  -- The number on the Chat button changes with every line.  Its name may not: a line between press and release would
  -- make it another button, and the click is lost.
  (barGs, bar) <- panelsWith [] (\g -> modifyIORef' (gsPanelOpen g) (Map.insert "Chat" False))
  barNames <- forM [0, 1, 2, 120] $ \n -> do
    writeIORef (gsChatUnread barGs) n
    (\cmds -> [ snd (T.breakOn "###" t) | ButtonToolbar 7020 t _ <- cmds ]) <$> bar
  same "the-chat-button-keeps-its-name" ["###tbchat"] (nub (concat barNames))
  -- A script's box with an "Ignore" of its own and two empty places.
  (_, box) <- panelsWith [] $ \g -> writeIORef (gsScriptDialog g) (Just ScriptDialogData
    { sdObjectID = BS.replicate 16 7, sdObjectName = "Gate Couch", sdMessage = "What now?", sdChannel = -5
    , sdButtons = ["Ignore", "-", "-"] })
  cmdsBox <- box
  let replies = [ fromIntegral (WidgetIds.scriptDialogBtn i) | i <- [0, 1, 2] ]
  same "our-ignore-answers" True (answers cmdsBox (fromIntegral WidgetIds.scriptDialogIgnore))
  same "the-script's-buttons-answer" replies (filter (answers cmdsBox) replies)
  same "the-script's-words-stay" ["Ignore", "-", "-"] [ seen t | r <- replies, (_, i, t) <- drawn cmdsBox, i == r ]
  wrong <- reverse <$> readIORef wrongRef
  gateAssert ("twins: " ++ intercalate "; " wrong) (null wrong)

-- [SCRIPT-BOX] A script's box was 300 pixels wide at any UI scale, or as wide and as high as the first one this person
-- ever got: of three names of 12 letters the third was cut off, on a 4K screen (scale 1.5) it was not there at all.
-- No engine and no font here, so the row is laid out by the engine's rules: a button = its words + 2 x 12 px, the next
-- one 9 px further, a line starts 15 px in, a ButtonWrap that does not fit starts a new line (renderer_c_api.cpp,
-- UI_BUTTON), all of it times the UI scale; the window's size is raw pixels. Words: segoeui.ttf at 20 px, else 7.2 px a letter.
scriptBoxSuite :: IO ()
scriptBoxSuite = withFreshDirectory "script-box" $ \_ -> do
  inventory <- newInventoryState
  wrongRef <- newIORef ([] :: [String])
  let same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = unless (want == got) $ modifyIORef' wrongRef ((what ++ " got " ++ show got) :)
      wordsPx :: Text -> Float
      wordsPx t = Map.findWithDefault (7.2 * fromIntegral (T.length t)) t $ Map.fromList
        [ ("Yes", 22.6), ("No", 20.1), ("Stop", 30.7), ("Next >", 45.5), ("Permissions", 78.2), ("Turn Off", 55.0)
        , ("Group Access", 90.0), ("Owner Only", 78.7), ("Everyone", 60.4) ]
      isReply :: Word32 -> Bool
      isReply i = i >= fromIntegral WidgetIds.scriptDialogBase && i < fromIntegral WidgetIds.scriptDialogIgnore
      -- (name, where its button ends), in the order drawn: scale, window width, "beside the last item?", next x, commands.
      walk :: Float -> Float -> Bool -> Float -> [UICmd] -> [(Text, Float)]
      walk _ _ _ _ [] = []
      walk scale width beside x (c : rest) =
        let left = 15 * scale
            put wraps label =
              let name = fst (T.breakOn "##" label)
                  w = (wordsPx name + 24) * scale
                  start = if not beside || (wraps && x + w > width - left) then left else x
              in (name, start + w) : walk scale width False (start + w + 9 * scale) rest
        in case c of
             SameLine                      -> walk scale width True x rest
             Button i label | isReply i     -> put False label
             ButtonWrap i label | isReply i -> put True label
             _                             -> walk scale width False left rest
      -- The size the window has: (width, does the height follow the content), and what is drawn in it.
      window name scale prepare = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        writeIORef (gsUiScale gs) scale
        () <- prepare gs
        cmds <- renderAllPanels gs (landmarksGateContext inventory)
        let (before, from) = break (== PanelSpec.panelWindowCommand name) cmds
            size = take 1 [ s | Just s <- map sizeOf (take 3 (reverse before)) ]
        pure (size, takeWhile (/= EndWindow) (drop 1 from))
      sizeOf :: UICmd -> Maybe (Float, Bool)
      sizeOf c = case c of
        SetWindowSizeAlways w h -> Just (w, h <= 0)
        SetWindowSize w _       -> Just (w, False)
        _                       -> Nothing
      dialog names g = writeIORef (gsScriptDialog g) (Just ScriptDialogData
        { sdObjectID = BS.replicate 16 7, sdObjectName = "Gate Couch", sdMessage = "What now?", sdChannel = -5
        , sdButtons = names })
      -- (names in the order drawn, those whose button ends outside the window)
      look scale names = do
        (size, inside) <- window "ScriptDialog" scale (dialog names)
        let width = maybe 0 fst (listToMaybe size)
            buttons = walk scale width False (15 * scale) inside
        pure (map fst buttons, [ name | (name, end) <- buttons, end > width - 1 ])
  (snd <$> look 1.0 ["Yes", "No", "Stop"]) >>= same "short-names-fit" []
  (fst <$> look 1.0 ["1", "2", "3", "4", "5"]) >>= same "the-first-three-are-the-bottom-row" ["4", "5", "1", "2", "3"]
  (snd <$> look 1.0 ["Group Access", "Owner Only", "Everyone"]) >>= same "cut-off-at-scale-1" []
  (snd <$> look 1.0 ["Animation set number one", "Animation set number two", "Animation set number six"]) >>= same "long-names-cut-off" []
  (snd <$> look 1.5 ["Next >", "Permissions", "Turn Off"]) >>= same "cut-off-on-a-4K-screen" []
  let follows name scale prepare = fst <$> window name scale prepare
  follows "ScriptDialog" 1.0 (dialog ["OK"]) >>= same "box-size" [(420, True)]
  follows "ScriptDialog" 1.5 (dialog ["OK"]) >>= same "box-size-4K" [(630, True)]
  follows "ScriptDialog" 1.0 (dialog ["!!llTextBox!!"]) >>= same "text-box-size" [(420, True)]
  let page g = writeIORef (gsLoadURLPrompt g) (Just ScriptPrompts.LoadURLMsg
        { ScriptPrompts.luObjectName = "Gate Sign", ScriptPrompts.luObjectID = testUuid 0x81, ScriptPrompts.luOwnerID = testUuid 0x82
        , ScriptPrompts.luOwnerIsGroup = False, ScriptPrompts.luMessage = "Our page", ScriptPrompts.luURL = "https://example.com/" })
  follows "LoadURL" 1.5 page >>= same "page-window-size" [(510, True)]
  -- The height is asked for while a box is new (its words or the UI scale are), not for as long as it is open.  The engine
  -- cuts a window to the room between the bars one frame after the content has given it its height: a box higher than that
  -- room, asked for the content's height in every frame, jumped between the two heights until it was answered.
  box <- newGUIStateWith PanelSpec.defaultPanelState
  let usual = landmarksGateContext inventory
      asksIn context name = do
        cmds <- renderAllPanels box context
        let (before, from) = break (== PanelSpec.panelWindowCommand name) cmds
        pure (not (null from) && or [ h <= 0 | SetWindowSizeAlways _ h <- take 3 (reverse before) ])
      framesIn context name n = mapM (const (asksIn context name)) [1 .. n :: Int]
      frames = framesIn usual
      whileNew = [True, True, True, False, False, False]
  dialog ["OK"] box
  frames "ScriptDialog" 6 >>= same "height-asked-for-while-new" whileNew
  dialog ["Yes", "No"] box
  frames "ScriptDialog" 6 >>= same "height-of-the-next-box" whileNew
  writeIORef (gsUiScale box) 1.5
  frames "ScriptDialog" 6 >>= same "height-at-a-new-scale" whileNew
  framesIn usual { pcWinHeight = pcWinHeight usual + 400 } "ScriptDialog" 6 >>= same "height-in-a-bigger-window" whileNew
  writeIORef (gsScriptDialog box) Nothing
  frames "ScriptDialog" 1 >>= same "closed" [False]
  dialog ["Yes", "No"] box
  frames "ScriptDialog" 6 >>= same "height-when-opened-again" whileNew
  page box
  frames "LoadURL" 6 >>= same "height-of-the-page-window" whileNew
  wrong <- reverse <$> readIORef wrongRef
  gateAssert ("scriptbox: " ++ intercalate "; " wrong) (null wrong)

-- [MAP-TILE] One wrong byte in a picture from the map server could send its decoder round in circles for ever: the tile
-- stayed empty, and one processor core was busy until the viewer was closed.  A tile that the test makes keeps its
-- pixels; three damaged copies of it (seed, [(place, wrong byte)]) have to end, in a picture or in a reason.  The 20 s
-- are the test's own limit: a decoder that has none is red here and does not hang the gate.
mapTileSuite :: IO ()
mapTileSuite = do
  wrongRef <- newIORef ([] :: [String])
  let wrong what = modifyIORef' wrongRef (what :)
      jpeg = BL.toStrict (Picture.encodeJpeg (Picture.generateImage
        (\x y -> Picture.PixelYCbCr8 (fromIntegral (8 * x)) (fromIntegral (8 * y)) 90) 32 32))
      -- Squares in two tones with a slope in each, all in one colour: a JPEG keeps one colour sample for four
      -- pixels, our decoder blends it with its neighbours and the other one repeats it (15 of 255 apart on "jpeg").
      checks = BL.toStrict (Picture.encodeJpeg (Picture.generateImage
        (\x y -> Picture.PixelYCbCr8 (fromIntegral (64 + 80 * ((x `div` 8 + y `div` 8) `mod` 2) + x `mod` 8 + 2 * (y `mod` 8))) 172 90) 32 32))
      direct = do
        rgba <- Picture.convertRGBA8 <$> Picture.decodeImage checks
        pure (fromIntegral (Picture.imageWidth rgba), fromIntegral (Picture.imageHeight rgba), Picture.imageData rgba)
      damage (place, byte) picture = BS.take place picture <> BS.cons byte (BS.drop (place + 1) picture)
      damaged :: [(Int, [(Int, Word8)])]
      damaged =
        [ (698, [(585, 3)])
        , (230, [(125, 193), (367, 87), (459, 173)])
        , (803, [(583, 141), (589, 79), (124, 36), (295, 185)]) ]
  good <- MapTile.decodeMapTile checks
  -- "direct" is another decoder: a value may be rounded another way, and no more than that. The same picture with red and
  -- blue swapped, or one row lower, has to be over the limit.
  let limit = 4 :: Int
      apart seen = case (seen, direct) of
        (Right (w, h, p), Right (w2, h2, q)) | (w, h) == (w2, h2) && StorableVec.length p == StorableVec.length q ->
          maximum (0 : zipWith (\x y -> abs (fromIntegral x - fromIntegral y) :: Int) (StorableVec.toList p) (StorableVec.toList q))
        _ -> 999
      remade change = (\(w, h, p) -> (w, h, StorableVec.fromList (change (StorableVec.toList p)))) <$> good
      swapped (red : green : blue : alpha : rest) = blue : green : red : alpha : swapped rest
      swapped rest = rest
      lower bytes = take (4 * 32) bytes ++ take (length bytes - 4 * 32) bytes
      (asItCame, mixed, shifted) = (apart good, apart (remade swapped), apart (remade lower))
  putStrLn ("map_tile.good-tile-keeps-its-pixels: at most " ++ show asItCame ++ " of 255 from the other decoder; red and blue swapped "
    ++ show mixed ++ ", one row lower " ++ show shifted)
  unless (asItCame <= limit) $
    wrong ("map_tile.good-tile-keeps-its-pixels: " ++ either id (const (show asItCame ++ " of 255 apart, 999 = another size")) good)
  unless (all (\n -> n > limit && n < 999) [mixed, shifted]) $
    wrong ("map_tile.good-tile-keeps-its-pixels: this row would not see swapped colours or a shifted row: " ++ show (mixed, shifted))
  -- Another size = another encoder: the wrong bytes are then in other places, so look for new ones.
  unless (BS.length jpeg == 649) $
    wrong ("map_tile.damaged-tile-ends: the test's tile has " ++ show (BS.length jpeg) ++ " bytes, not 649")
  forM_ damaged $ \(seed, wrongBytes) -> do
    began <- getMonotonicTime
    ended <- timeout 20000000 $ do
      result <- MapTile.decodeMapTile (foldr damage jpeg wrongBytes)
      case result of
        Left why             -> unwords (lines why) <$ evaluate (length why)
        Right (w, h, pixels) -> (show w ++ " x " ++ show h ++ " pixels") <$ evaluate pixels
    took <- subtract began <$> getMonotonicTime
    let row = "map_tile.damaged-tile-ends: tile " ++ show seed
    case ended of
      Nothing  -> wrong (row ++ " is still being decoded after 20 s")
      Just how -> putStrLn (row ++ " ended after " ++ show (round (1000 * took) :: Int) ++ " ms: " ++ how)
  found <- reverse <$> readIORef wrongRef
  gateAssert (intercalate "; " found) (null found)

-- Message windows gate -----------------------------------------------------

-- [CHATWIN] The Messages window came up 500 x 300 pixels at every interface scale, and at scale 1 the rows above and
-- below the messages need 292 of them: not one line could be read (click run 2026-12-22).  The suite lays the real
-- commands out with the engine's own measures (overlay_system.cpp: font 20 px, style sizes times 1.5 cut to whole
-- pixels, all times the scale) and counts the lines of messages that are left.  The engine holds a window to its
-- smallest size whenever it draws it (ui_components.h floaterBeforeBegin), so that size counts for a saved layout too.
chatWindowsSuite :: IO ()
chatWindowsSuite = do
  inventory <- newInventoryState
  gs <- newGUIStateWith (foldr (`Map.insert` True) PanelSpec.defaultPanelState ["Chat", "IM", "GroupChat"])
  writeIORef (gsChatLogEnabled gs) False
  let talk name = IMSession
        { isPartnerName = name, isMessages = Seq.empty, isScrollBottom = False, isUnread = 0, isGroup = False
        , isWindowOpen = False, isTyping = False, isOurTyping = False, isMuted = False }
      person = uuidBytes (testUuid 0xC1)
      club = uuidBytes (testUuid 0xC3)
      draw = renderAllPanels gs (landmarksGateContext inventory)
      begins name c = case c of
        BeginWindow t        -> name `T.isPrefixOf` t
        BeginWindowClose _ t -> name `T.isPrefixOf` t
        _                    -> False
      places c = case c of
        SetWindowPos _ _        -> True
        SetWindowPosAlways _ _  -> True
        SetWindowSize _ _       -> True
        SetWindowSizeAlways _ _ -> True
        SetWindowMinSize _ _    -> True
        _                       -> False
      -- What places the window, and what is in it.
      windowOf name cmds = case break (begins name) cmds of
        (before, _ : after) -> (takeWhile places (reverse before), takeWhile (/= EndWindow) after)
        _                   -> ([], [])
      smallest placing = [ (w, h) | SetWindowMinSize w h <- placing ]
  writeIORef (gsIMSessions gs) (Map.fromList
    [ (person, talk "Gate Friend"), (uuidBytes (testUuid 0xC2), (talk "Gate Popped") { isWindowOpen = True })
    , (club, (talk "Gate Club") { isGroup = True }) ])
  guiAddGroupChatSession gs club "Gate Club"
  writeIORef (gsActiveIMTab gs) (Just person)
  wrongRef <- newIORef ([] :: [String])
  let check label ok = unless ok (modifyIORef' wrongRef (label :))
  forM_ [0.5, 0.75, 1, 1.5, 2] $ \scale -> do
    writeIORef (gsUiScale gs) scale
    cmds <- draw
    forM_ [("messages", "Messages"), ("pop-out", "Gate Popped"), ("group-chat", "Group Chat"), ("nearby", "Chat  [")] $ \(what, name) -> do
      let (placing, inside) = windowOf name cmds
          at size = messageLines scale size inside
          says part sizes = "chatwin." ++ what ++ "-" ++ part ++ " at scale " ++ show scale ++ ": "
            ++ show [ (size, at size) | size <- sizes ] ++ " (size, lines of messages)"
          opened = [ (w, h) | SetWindowSize w h <- placing ]
      check (says "first-size" opened) (map ((>= 8) . at) opened == [True])
      check (says "smallest-size" (smallest placing)) (map ((>= 5) . at) (smallest placing) == [True])
  wrong <- reverse <$> readIORef wrongRef
  gateAssert (intercalate "; " wrong) (null wrong)
  -- Docked into a corner the slot owns the size, but only that of the Messages window, not of the pop-outs.
  writeIORef (gsUiScale gs) 1
  modifyIORef' (gsDockLayout gs) (\dl -> dl { dlSlots = Map.singleton DockTR "IM" })
  docked <- replicateM 2 draw
  gateAssert "chatwin.docked-messages-keep-the-slot" (all (null . smallest . fst . windowOf "Messages") docked)
  gateAssert "chatwin.docked-pop-out-keeps-its-smallest-size"
    (all ((== 1) . length . smallest . fst . windowOf "Gate Popped") docked)
  putStrLn "CHAT_WINDOWS_GATE PASS scales=0.5,0.75,1,1.5,2 first>=8-lines smallest>=5-lines docked=slot-size(pop-outs keep theirs)"

-- | How many lines of messages a window of this size shows at this scale.  A letter is 7.5 px wide, as in the picture.
messageLines :: Float -> (Float, Float) -> [UICmd] -> Float
messageLines scale (w, h) cmds = case break isChild cmds of
    (above, child : inside) ->
      (h - frame - 2 * px 8 - rowsHigh above - below child) / lineHigh child
        - (if UIText " " `elem` takeWhile (/= EndChild) inside then 1 else 0)   -- the empty line at the end
    _ -> 0
  where
    px :: Float -> Float
    px v = fromIntegral (floor (v * 1.5 * scale) :: Int)
    font = 20 * scale
    frame = font + 2 * px 3
    wide t = 7.5 * scale * fromIntegral (T.length (fst (T.breakOn "##" t)))
    isChild c = case c of
      BeginChild {}       -> True
      BeginChildSpaced {} -> True
      _                   -> False
    lineHigh c = case c of
      BeginChildSpaced _ _ _ _ k -> font + px 4 * k
      _                          -> font + px 4
    -- The text box with one row in it, and the line above it.
    below c = case c of
      BeginChild _ _ r _         -> max (negate r) (frame + px 4 + 12)
      BeginChildSpaced _ _ r _ _ -> max (negate r) (frame + px 4 + 12)
      _                          -> 0
    rowsHigh above = let (done, row, _) = foldl step (0, Nothing, False) above in done + closed row
    closed = maybe 0 ((+ px 4) . snd)
    -- The rows above, the row being filled (how wide, how high), whether the next thing stays on it.
    step (done, row, beside) c = case (c, size c) of
      (SameLine, _) -> (done, row, True)
      (_, Nothing)  -> (done, row, beside)
      (_, Just (itemW, itemH, wraps)) -> case row of
        Just (x, high) | beside, not (wraps && x + px 6 + itemW > w - 2 * px 10) ->
          (done, Just (x + px 6 + itemW, max high itemH), False)
        _ -> (done + closed row, Just (itemW, itemH), False)
    size c = case c of
      ColorText t _ _ _       -> Just (wide t, font, False)
      UIText t                -> Just (wide t, font, False)
      TextButton _ t _ _ _    -> Just (wide t, font, False)
      Button _ t              -> Just (wide t + 2 * px 8, frame, False)
      ColorButton _ t _ _ _   -> Just (wide t + 2 * px 8, frame, False)
      ButtonWrap _ t          -> Just (wide t + 2 * px 8, frame, True)
      InputText _ _           -> Just (200 * scale, frame, False)
      InputTextPersist _ _ _  -> Just (200 * scale, frame, False)
      TabBarBegin _ _         -> Just (0, frame, False)
      Separator               -> Just (0, 0, False)
      _                       -> Nothing

-- Old object numbers gate ----------------------------------------------------

-- [OBJECT-NUMBER] A region numbers its objects, and the next region gives the same numbers to other objects. The object menu and
-- the Inspector stayed open over a teleport or a border, and Take, Delete, Return, Drop went out with the old number: to
-- whatever has it over there. Every order now looks the number up at the click, by the object's full id.
oldNumberSuite :: IO ()
oldNumberSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  sent <- newIORef ([] :: [Word32])
  numberNow <- newIORef (0 :: Word32)
  let lamp = testUuid 0xB0
      note lid = modifyIORef' sent (++ [lid])
      actions = ViewerActions
        { vaObjectNumber = \full was -> if (full, was) == (lamp, 7) then readIORef numberNow else pure 0
        , vaTouchObject = note, vaReturnObject = note, vaAttachToSkull = note, vaDropAttachment = note
        , vaAttachAt = \_ lid -> note lid, vaDeRezMenu = \_ lid -> Right lamp <$ note lid }
      menu = ContextMenuData
        { cmLocalID = 7, cmFullID = lamp, cmName = "Gate Lamp", cmObjType = "Prim", cmMouseX = 0, cmMouseY = 0, cmHoverHash = 0
        , cmHoverSet = [], cmHudState = 0, cmInWorld = True, cmOwnedBySelf = True, cmCanCopy = True, cmAttachList = True
        , cmSelfAttach = Just (7, lamp) }
      inspected = PickedObject
        { poLocalID = 7, poFullID = lamp, poName = "Gate Lamp", poPosX = 0, poPosY = 0, poPosZ = 0
        , poType = "Prim", poOwnerUUID = "", poDescription = "", poGroupUUID = "", poOwnerMask = 0
        , poNextOwnerMask = 0, poSaleType = 0, poSalePrice = 0 }
      open = writeIORef (gsContextMenu gs) (Just menu) >> writeIORef (gsPickedObject gs) (Just inspected)
      button b = handleUIEvents gs actions "Gate" "Resident" [ButtonClicked b]
      typed line = setInputBuf 1001 line >> handleUIEvents gs actions "Gate" "Resident" [TextChanged 1001]
      orders =
        [ ("menu Touch", button 4300), ("menu Return", button 4316), ("menu Attach to Skull", button 4322)
        , ("menu Take", button 4323), ("menu Take Copy", button 4324), ("menu Delete", button 4325), ("menu Drop", button 4328)
        , ("menu Attach at a point", button (fromIntegral BP.attachMenuFirstId)), ("Inspector Touch", button 4202)
        , ("/return", typed "/return"), ("/return lamp", typed "/return lamp") ]
      -- each order alone, with the menu and the Inspector freshly open on the lamp that was number 7 when they opened
      out number = do
        writeIORef numberNow number
        forM orders $ \(what, order) -> do
          open
          writeIORef sent []
          writeIORef (gsToasts gs) []
          order
          got <- readIORef sent
          told <- not . null <$> readIORef (gsToasts gs)
          stillOpen <- isJust <$> readIORef (gsContextMenu gs)
          pure (what, got, told, stillOpen && "menu " `isPrefixOf` what)
  here <- out 7
  gateAssert ("old_number.witness: an order for an object that is here did not go out: " ++ show here)
    (and [ got == [7] && not told && not left | (_, got, told, left) <- here ])
  gone <- out 0
  gateAssert ("old_number.gone: an order went out for an object that is not in this region: " ++ show [ w | (w, got, _, _) <- gone, not (null got) ])
    (and [ null got | (_, got, _, _) <- gone ])
  gateAssert ("old_number.told: nobody says that nothing was sent, or the menu stays: " ++ show [ w | (w, _, told, left) <- gone, not told || left ])
    (and [ told && not left | (_, _, told, left) <- gone ])
  moved <- out 9
  gateAssert ("old_number.moved: the object has number 9 here, sent: " ++ show [ (w, got) | (w, got, _, _) <- moved, got /= [9] ])
    (and [ got == [9] | (_, got, _, _) <- moved ])
  open
  guiSetBuildSelection (gsBuildState gs) [7] 0 0 0 0 0 0 1 1 1
  guiForgetObjects gs
  kept <- (,,) <$> (isJust <$> readIORef (gsContextMenu gs)) <*> (isJust <$> readIORef (gsPickedObject gs))
               <*> (bsSelectedObjects <$> readIORef (gsBuildState gs))
  gateAssert ("old_number.region: menu, Inspector, Build's selection after leaving the region: " ++ show kept) (kept == (False, False, []))
  putStrLn ("OLD_NUMBER_GATE PASS orders=" ++ show (length orders) ++ " here=sent gone=not-sent+told moved=number-now region=closed")

-- The step every teleport and every border crossing takes closes both. This reads the source: the step itself needs the engine.
oldNumberTeleportSuite :: FilePath -> IO ()
oldNumberTeleportSuite root = do
  src <- filter (/= '\r') . BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "TeleportHandler.hs")
  let body = [ l | l <- takeWhile inBody (drop 1 (dropWhile (/= "teleportLocalTeardown ctx = do") (lines src)))
                 , not ("--" `isPrefixOf` dropWhile isSpace l) ]
      inBody l = null l || " " `isPrefixOf` l
  mainProgram <- filter (/= '\r') . BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  gateAssert "old_number.wiring: an order no longer asks the scene for the object's number (app/OpenGirl.hs, vaObjectNumber)"
    (any (isPrefixOf ", vaObjectNumber = sceneNumberNow" . dropWhile isSpace) (lines mainProgram))
  gateAssert "old_number.teardown: teleportLocalTeardown not found in src/Viewer/TeleportHandler.hs" (length body > 50)
  gateAssert "old_number.teardown: a teleport or a border leaves the object menu and the Inspector open"
    (any ("guiForgetObjects (tcGuiState ctx)" `isInfixOf`) body)
  putStrLn "OLD_NUMBER_TP_GATE PASS teardown=closes-menu+inspector"

-- Toast buttons gate -------------------------------------------------------

-- [TOAST-BTN] A click on a toast's button answers the toast it was drawn on, or nothing when that one is gone.  A gift comes
-- in as from the grid, a hundred numbers later a script asks for a permission: Accept on the gift reaches the gift only.
-- Dismiss goes by the toast too, not by its place in the list, which a new toast shifts.
toastButtonSuite :: IO ()
toastButtonSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  didRef <- newIORef ([] :: [String])
  wrongRef <- newIORef ([] :: [String])
  let (giver, offer) = (testUuid 0x71, testUuid 0x72)
      quiet _ = pure ()
      did what = modifyIORef' didRef (what :)
      actions = ViewerActions
        { vaSendIM = \who session _ _ dialog -> did ("im " ++ show (who == giver, session == offer, dialog))
        , vaGrantScriptPerm = \_ _ mask -> did ("permission " ++ show mask) }
      same :: (Eq a, Show a) => String -> a -> a -> IO ()
      same what want got = unless (want == got) $ modifyIORef' wrongRef ((what ++ " got " ++ show got) :)
      titles = map tnTitle <$> readIORef (gsToasts gs)
      -- What is drawn, the newest toast first: label and number of each button.
      drawn = (\ui -> [ (label, i) | Button i label <- ui ]) <$> renderToasts gs 1920 1080
      click i = do
        writeIORef didRef []
        processUIEvents gs [ButtonClicked i]
        handleUIEvents gs actions "Gate" "Resident" [ButtonClicked i]
        reverse <$> readIORef didRef
      clickOn label buttons = concat <$> mapM click (take 1 [ i | (l, i) <- buttons, l == label ])
  wireInstantMessage gs quiet quiet (uuidBytes giver) (uuidBytes offer) (uuidToString giver) "Gate Giver" "Nice Hat" 4
  gift <- map tnId <$> readIORef (gsToasts gs)
  forM_ [1 .. 99 :: Int] $ \_ -> guiAddToast gs "Parcel" "passing by" [] BS.empty 60 >>= guiDismissToast gs
  asked <- guiAddQuestionToast gs "Script Permission" "Vendor asks" ("Grant", "Deny")
    (ScriptPermissions.encodeScriptPermPayload (uuidBytes (testUuid 0x73)) (uuidBytes (testUuid 0x74)) 0x4) 600
  gateAssert ("toast.a-hundred-numbers-apart: " ++ show (gift, asked)) (map (+ 100) gift == [asked])
  both <- drawn
  same "drawn" ["Grant", "Deny", "Dismiss", "Accept", "Decline", "Dismiss"] (map fst both)
  same "each-button-its-own-number" 6 (length (nub (map snd both)))
  clickOn "Accept" both >>= same "accept-reaches-the-gift-only" ["im (True,True,5)"]
  titles >>= same "the-request-is-still-there" ["Script Permission"]
  clickOn "Accept" both >>= same "a-toast-that-is-gone-answers-nothing" []
  titles >>= same "nor-does-another-one-go" ["Script Permission"]
  clickOn "Deny" both >>= same "deny-reaches-the-request" ["permission 0"]
  titles >>= same "nothing-left" []
  _ <- guiAddToast gs "Older" "one" [] BS.empty 60
  _ <- guiAddToast gs "Newer" "two" [] BS.empty 60
  two <- drawn
  _ <- guiAddToast gs "Newest" "came between the picture and the click" [] BS.empty 60
  _ <- clickOn "Dismiss" two
  titles >>= same "dismiss-takes-its-own-toast" ["Newest", "Older"]
  same "number-and-back" [] $ take 3
    [ (n, b) | n <- [0 .. 300] ++ [99999999], b <- [minBound .. maxBound]
             , WidgetIds.toastButtonAt (WidgetIds.toastButton n b) /= Just (n, b) ]
  wrong <- reverse <$> readIORef wrongRef
  gateAssert ("toast.buttons: " ++ show (length wrong) ++ " wrong: " ++ show wrong) (null wrong)
  putStrLn "TOAST_BUTTONS_GATE PASS accept=its-own-toast gone=nothing deny=its-own-toast dismiss=its-own-toast numbers=distinct"

-- [UNMUTE-ONE] Mute List: the row of the person who is unmuted is gone with the click, and the next one lies under the
-- mouse.  The second click of a double click unmuted that person, too, here and on the account's list, without a word.
-- The clicks go where the user's go: to the button that stands in the first row at that moment.
unmuteOneSuite :: IO ()
unmuteOneSuite = withFreshDirectory "unmute-one" $ \_ -> do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  toldRef <- newIORef ([] :: [(Bool, String)])
  writeIORef (gsMuteToGrid gs) (\on who _ -> modifyIORef' toldRef (++ [(on, who)]))
  let person n = uuidToString (testUuid n)
      (anna, bert, cora) = (person 0x30, person 0x31, person 0x32)
      people = Set.fromList [anna, bert, cora]
      clickFirstRow = do
        cmds <- renderMuteList gs
        forM_ (take 1 [ i | Button i t <- cmds, "Unmute##" `T.isPrefixOf` t ]) $ \i -> do
          processUIEvents gs [ButtonClicked i]
          handleUIEvents gs ViewerActions {} "Gate" "Resident" [ButtonClicked i]
      expect what want = do
        got <- (,) <$> (Set.toList <$> readIORef (gsMuted gs)) <*> readIORef toldRef
        gateAssert ("unmute_one." ++ what ++ ": (still muted, told the grid) = " ++ show got) (got == want)
  writeIORef (gsMuted gs) people
  writeIORef (gsMutedHere gs) (people, Set.empty)
  clickFirstRow
  expect "one-click-frees-one" ([bert, cora], [(False, anna)])
  clickFirstRow
  expect "a-double-click-frees-nobody-else" ([bert, cora], [(False, anna)])
  threadDelay 800000
  clickFirstRow
  expect "a-click-after-the-pause-works" ([cora], [(False, anna), (False, bert)])
  threadDelay 50000   -- the writer thread saves muted_avatars.txt in the folder that is current when it writes: this one
  putStrLn "UNMUTE_ONE_GATE PASS double-click=one-person after-the-pause=works"

-- Group Chat panel gate ----------------------------------------------------

-- [GCPANEL] The panel's buttons had the numbers of the IM and Profile buttons of the people nearby (9200-9399): the X
-- opened a conversation with the first person nearby, and nothing in the panel worked.  Here every button is found by its
-- text in what is drawn and clicked as the viewer does it (UIEventDispatch: processUIEvents, then handleUIEvents), with a
-- hundred people nearby.  The list of people was a tree that was closed without having been open (ImGui's error box).
groupPanelSuite :: IO ()
groupPanelSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  let club n = uuidBytes (testUuid n)
      (late, one, two) = (club 0xD1, club 0xD2, club 0xD3)   -- late sorts in front of the other two
      person n = T.pack (uuidToString (testUuid n))
      crowd = [ (person n, "Person " <> T.pack (show n)) | n <- [0x40 .. 0x57] ]
      (anna, bert) = (person 0x30, person 0x31)
      line from text = IMMessage { imFrom = from, imText = text, imTime = "12:00", imIsMe = False }
      talk name = IMSession
        { isPartnerName = name, isMessages = Seq.fromList [line "Anna Lee" "hello all", line "Bert Resident" "buy this"]
        , isScrollBottom = False, isUnread = 0, isGroup = True, isWindowOpen = False, isTyping = False
        , isOurTyping = False, isMuted = False }
      openClub key name = do
        modifyIORef' (gsIMSessions gs) (Map.insert key (talk name))
        guiAddGroupChatSession gs key name
      draw = renderGroupChatPanel (\t -> [UIText t]) gs
      send i = do
        processUIEvents gs [ButtonClicked i]
        handleUIEvents gs ViewerActions {} "Gate" "Resident" [ButtonClicked i]
      idOf what cmds = do
        let ids = [ i | c <- cmds, Just (i, t) <- [button c], what == T.takeWhile (`notElem` ("#(" :: String)) t ]
        gateAssert ("gcpanel.one-button-" ++ T.unpack what ++ " found=" ++ show (length ids)) (length ids == 1)
        pure (case ids of { i : _ -> i; [] -> 0 })
      button c = case c of
        Button i t     -> Just (i, t)
        ButtonWrap i t -> Just (i, t)
        _              -> Nothing
      press what = draw >>= idOf what >>= send
      session key = Map.lookup key <$> readIORef (gsIMSessions gs)
      is what key = maybe False what <$> session key
      -- The people's Mute buttons, each with the name beside it.
      rows cmds = [ (name, i) | (Button i t, SameLine, ColorText name _ _ _) <- zip3 cmds (drop 1 cmds) (drop 2 cmds)
                              , "ute##pm" `T.isInfixOf` t ]
      says text = elem (UIText text)
  openClub one "Gate One"
  openClub two "Gate Two"
  writeIORef (gsNearby gs) [ NearbyAvatar { naUUID = person n, naName = "Nearby " <> T.pack (show n), naX = 1, naY = 2, naZ = 3 }
                           | n <- [0x100 .. 0x163] ]
  -- Bert's name comes after the grid has listed him, as most names do; the grid's own lines say "Bert Resident".
  forM_ ([(anna, "Anna Lee"), (bert, "00000031...")] ++ crowd) $ \(who, name) -> guiGroupChatAgentEnter gs two who name
  guiCacheName gs (T.unpack bert) "Bert"
  writeIORef (gsGroupChatActiveTab gs) (Just two)
  let theTwo what = do
        keys <- Map.keys <$> readIORef (gsIMSessions gs)
        gateAssert ("gcpanel." ++ what ++ "-opens-nobody-elses-conversation") (keys == [one, two])
  -- 1. The buttons of the conversation on screen, and only of that one.
  -- [GROUP-CLEAR] "Clear" asks first, by name; "Keep them" and every other button end the question.
  let emptied = mapM (is (Seq.null . isMessages)) [one, two]
      asked = any (\c -> case c of { UIText t -> "Gate Two?" `T.isInfixOf` t; _ -> False }) <$> draw
  press "Clear"
  asks <- (,) <$> asked <*> emptied
  gateAssert ("gcpanel.clear-asks-first: " ++ show asks) (asks == (True, [False, False]))
  yes <- draw >>= idOf "Clear them"
  press "Keep them"
  send yes
  keeps <- (,) <$> asked <*> emptied
  gateAssert ("gcpanel.keep-them-keeps: " ++ show keeps) (keeps == (False, [False, False]))
  press "Clear"
  mapM_ press ["Mute", "Unmute"]
  gateAssert "gcpanel.another-button-ends-the-question" . not =<< asked
  press "Clear"
  press "Clear them"
  theTwo "clear"
  cleared <- emptied
  gateAssert "gcpanel.clear-empties-the-one-on-screen" (cleared == [False, True])
  openClub two "Gate Two"
  press "Mute"
  theTwo "mute"
  muted <- mapM (is isMuted) [one, two]
  gateAssert "gcpanel.mute-mutes-the-one-on-screen" (muted == [False, True])
  press "Unmute"
  gateAssert "gcpanel.unmute" . not =<< is isMuted two
  press "Pop Out"
  theTwo "pop-out"
  popped <- mapM (is isWindowOpen) [one, two]
  gateAssert "gcpanel.pop-out-opens-the-one-on-screen" (popped == [False, True])
  -- Messages stays closed: a popped-out conversation is drawn without it (suite popout_stays).
  gateAssert "gcpanel.pop-out-leaves-messages-closed" . (/= Just True) . Map.lookup "IM" =<< readIORef (gsPanelOpen gs)
  -- 2. The people: hidden until asked for, then everybody the grid lists, each with a Mute of their own.
  hidden <- draw
  gateAssert "gcpanel.people-hidden-first" (null (rows hidden))
  press "People "
  shown <- draw
  let names = map fst (rows shown)
  gateAssert ("gcpanel.people-shown " ++ show (length names)) (names == "Anna Lee" : "Bert" : map snd crowd)
  gateAssert "gcpanel.people-no-id-twice" (Set.size (Set.fromList (map snd (rows shown))) == 26)
  gateAssert "gcpanel.no-tree" (null [ () | TreePop <- hidden ++ shown ] && null [ () | TreePush _ _ <- hidden ++ shown ])
  gateAssert "gcpanel.both-lines-before-the-mute" (says "hello all" shown && says "buy this" shown)
  forM_ (lookup "Bert" (rows shown)) send
  quieter <- draw
  gateAssert "gcpanel.person-mute-hides-their-lines" (says "hello all" quieter && not (says "buy this" quieter))
  theTwo "person-mute"
  forM_ [ i | (name, i) <- rows quieter, name /= "Bert" ] send
  allMuted <- maybe Set.empty gcMutedParticipants . Map.lookup two <$> readIORef (gsGroupChatSessions gs)
  gateAssert ("gcpanel.each-button-mutes-its-own-person " ++ show (Set.size allMuted))
    (allMuted == Set.fromList (anna : bert : map fst crowd))
  -- 3. With the list open the smallest window still shows five lines of messages.
  forM_ [0.5, 0.75, 1, 1.5, 2] $ \scale -> do
    writeIORef (gsUiScale gs) scale
    cmds <- draw
    let inside = drop 1 (dropWhile (not . begins) cmds)
        begins c = case c of { BeginWindow _ -> True; BeginWindowClose _ _ -> True; _ -> False }
        isPeople c = case c of { BeginChild t _ _ _ -> "##gc_people" `T.isPrefixOf` t; _ -> False }
        (above, list) = break isPeople inside
        high = case list of { BeginChild _ _ h _ : _ -> h; _ -> 0 }
        below = drop 1 (dropWhile (/= EndChild) list)
        left = [ messageLines scale (w, h - high - 6 * scale) (above ++ below) | SetWindowMinSize w h <- cmds ]
    gateAssert ("gcpanel.lines-left-under-the-people at scale " ++ show scale ++ ": " ++ show left)
      (high > 0 && map (>= 5) left == [True])
  writeIORef (gsUiScale gs) 1
  -- 4. The click belongs to the conversation that was on screen, whatever has opened in front of it since.
  oldX <- draw >>= idOf "X"
  openClub late "Gate Late"
  writeIORef (gsGroupChatActiveTab gs) (Just one)
  _ <- draw
  send oldX
  left2 <- Map.keys <$> readIORef (gsIMSessions gs)
  gateAssert ("gcpanel.x-closes-its-own-conversation " ++ show (length left2)) (left2 == [late, one])
  -- And the next X works although no tab has been clicked since.
  press "X"
  press "X"
  gateAssert "gcpanel.x-again-without-a-tab-click" . Map.null =<< readIORef (gsIMSessions gs)
  -- A line that comes later brings the group back into the panel.  Not group two: everybody in it is muted by now.
  guiAddGroupIMMessage gs one "Anna Lee" "still here" False
  gateAssert "gcpanel.a-new-line-brings-it-back" . says "still here" =<< draw
  putStrLn "GROUP_PANEL_GATE PASS buttons=Clear,Mute,Pop-Out,People,X(own conversation) people=26(each their own Mute) tree=none lines-under-the-list>=5"

-- Friendship offer gate ----------------------------------------------------

-- [A5] An offer (dialog 38) comes in through the receive loop's dispatcher, the person clicks Accept or Decline, and
-- the bytes are read back from a socket.  The expected bytes are written out from Linden's message template (Low 297
-- and 298): both name the offer by the ID its message came with, accept also names our Calling Cards folder.  No
-- IM 39 / 40 may go to the other person: those were all we sent before, so the region never heard an answer.
friendshipOfferSuite :: IO ()
friendshipOfferSuite = do
  let ourAgent = testUuid 0x10
      ourSession = testUuid 0x20
      ada = testUuid 0x30
      bob = testUuid 0x31
      cleo = testUuid 0x32
      theirSession = testUuid 0x40
      adaOffer = testUuid 0x50
      bobOffer = testUuid 0x51
      cards = testUuid 0x60
      -- Flags, then the message: the four bytes of the sequence number only say what was sent before.
      withoutSeq packet = BS.take 1 packet <> BS.drop 5 packet
      answer number offerId folder = BS.pack $ concat
        [ [0x40], [0], [0xFF, 0xFF, 0x01, number]
        , rawUuid ourAgent, rawUuid ourSession, rawUuid offerId, folder ]
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  peerImRef <- newIORef (0 :: Int)
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
          Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
            Socket.close $ \sock -> do
    Socket.bind receiver
      (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    receiverAddress <- Socket.getSocketName receiver
    Socket.connect sock receiverAddress
    cfg <- newUdpConfig sock ourAgent ourSession 0 terrain
    writeIORef (ucOnIM cfg) $ \fromId name msg dialog transactionId ->
      wireInstantMessage guiState (const (pure ())) (const (pure ()))
        (uuidBytes fromId) (uuidBytes transactionId)
        (uuidToString fromId) name msg dialog
    let actions = ViewerActions
          { vaAnswerFriendship = sendFriendshipAnswer cfg cards
          , vaSendIM = \_ _ _ _ _ -> modifyIORef' peerImRef (+ 1) }
        click button = handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked button]
        nextPacket = fmap withoutSeq <$> timeout 2000000 (SocketBS.recv receiver 2048)

    handlePacket cfg (synthImprovedIM 101 ada theirSession ourAgent adaOffer "Ada Resident" "Friends?" 38)
    click 11900
    accepted <- nextPacket
    gateAssert "friend.accept-wire-bytes" (accepted == Just (answer 0x29 adaOffer (1 : rawUuid cards)))

    handlePacket cfg (synthImprovedIM 102 bob theirSession ourAgent bobOffer "Bob Resident" "Friends?" 38)
    click 11901
    declined <- nextPacket
    gateAssert "friend.decline-wire-bytes" (declined == Just (answer 0x2A bobOffer []))

    peerIms <- readIORef peerImRef
    gateAssert ("friend.instant-messages-sent-to-the-other-person: " ++ show peerIms) (peerIms == 0)
    questions <- readIORef (gsPendingNotifs guiState)
    gateAssert "friend.answer-did-not-close-the-question" (null questions)

    -- Someone took OUR offer: the region says so with dialog 39.
    handlePacket cfg (synthImprovedIM 103 cleo theirSession ourAgent (testUuid 0x52) "Cleo Resident" "" 39)
    friends <- readIORef (gsFriends guiState)
    let known who = (\f -> (fiOnline f, fiRightsGiven f, fiRightsHas f)) <$> Map.lookup (uuidToString who) friends
    -- With 0 here the chat command /editright (it sends the rights we know, one bit changed) took it away again.
    gateAssert "friend.new-friend-starts-with-sees-me-online"
      (known ada == Just (True, 1, 1) && known cleo == Just (True, 1, 1) && known bob == Nothing)

    -- Our own offer names OUR Calling Cards folder (it used to carry the other person's ID a second time).
    sendFriendshipOffer cfg cards bob "Gate Resident"
    offered <- nextPacket
    gateAssert "friend.offer-names-our-calling-cards-folder"
      (fmap (BS.isInfixOf (uuidBytes cards)) offered == Just True)
  putStrLn "FRIEND_OFFER_GATE PASS accept=Low297 decline=Low298 peer_im=0 rights=1/1 offer=folder"

-- Group chat gate ----------------------------------------------------------

-- [IMC-3] Somebody's line opens a group's tab and we answer in it.  The grid takes a line (dialog 17) only from a person
-- who is in the group's chat, so the start (15) has to go first and the line waits for the grid's yes.  The grid's
-- answers come in through the event queue's own decoder.  Before: [17] at once, the grid refused it (our logs of 09-27
-- and 10-01 hold five such answers, all thrown away) and the tab showed the line as said.
groupChatSuite :: IO ()
groupChatSuite = do
  let us = testUuid 0x10
      ada = testUuid 0x30
      builders = testUuid 0x70
      ravens = testUuid 0xB0
      party = testUuid 0xC0          -- a chat between several people: no group of ours
      key = uuidBytes builders
      grp name n = GroupInfo { giGroupId = uuidToString n, giName = name, giTitle = "" }
      start = (builders, 15, "")
      said text = (builders, 17, text)
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  guiSetOurAgentId gs (uuidToString us)
  writeIORef (gsGroups gs) [grp "Gate Builders" builders, grp "Gate Ravens" ravens]
  sentRef <- newIORef ([] :: [(LLUUID, Int, String)])
  askedRef <- newIORef ([] :: [LLUUID])     -- the names we asked the grid for
  let quiet = const (pure ())
      actions = ViewerActions { vaSendIM = \_ sess _ text dialog -> modifyIORef' sentRef ((sess, dialog, text) :) }
      frame events = handleUIEvents gs actions "Gate" "Resident" events
      -- What went out since the last look, oldest first.
      sent = reverse <$> atomicModifyIORef' sentRef (\s -> ([], s))
      -- Enter in a box: the stand-in engine hands over the text of box 1001, whichever box it was (ffi_stubs.c).
      enterIn box line = setInputBuf 1001 line >> frame [TextChanged box]
      -- The box of a conversation is the one its drawing shows ([CHATBOX]); the open tab's comes first.
      boxesOf cmds = [box | InputTextChat box _ _ <- cmds]
      typeInTab tab line = do
        writeIORef (gsActiveIMTab gs) (Just (uuidBytes tab))
        boxesOf <$> renderIM gs >>= mapM_ (\box -> enterIn box line) . take 1
      -- The Group Chat panel draws one box, the one of its open tab.
      openPanelTab tab = writeIORef (gsGroupChatActiveTab gs) (Just (uuidBytes tab))
      typeInPanel line = boxesOf <$> renderGroupChatPanel (const []) gs >>= mapM_ (\box -> enterIn box line)
      linesIn tab = maybe [] (map (\m -> (imFrom m, imText m)) . toList . isMessages) . Map.lookup (uuidBytes tab)
                      <$> readIORef (gsIMSessions gs)
      tabLines = linesIn builders
      decoder = EQCallback
        { eqOnChildEvent = \_ _ -> pure ()
        , eqOnParcelProperties = \_ _ _ _ _ -> pure ()
        , eqOnTeleportFinish = \_ _ _ _ _ _ -> pure ()
        , eqOnTeleportLocal = \_ _ _ _ _ _ _ -> pure ()
        , eqOnTeleportFailed = \_ _ -> pure ()
        , eqOnGenericMessage = \_ -> pure ()
        , eqOnChatterBoxInvitation = wireChatterBoxInvitation gs quiet
        , eqOnChatterBoxSessionStart = wireChatterBoxSessionStart gs quiet
        , eqOnChatterBoxSessionEvent = wireChatterBoxSessionEvent gs quiet
        , eqOnChatterBoxAgentListUpdate = wireChatterBoxAgentListUpdate gs quiet (\who -> modifyIORef' askedRef (++ who))
        , eqOnCrossedRegion = \_ _ _ _ _ -> pure ()
        , eqOnObjectAnimation = \_ _ -> pure ()
        , eqOnAgentGroupDataUpdate = \_ -> pure ()
        }
      grid name body = dispatchOne decoder (LLSDMap (Map.fromList
        [("message", LLSDString name), ("body", LLSDMap (Map.fromList body))]))
      invite tab who name text = grid "ChatterBoxInvitation"
        [ ("session_id", LLSDUUID tab)
        , ("instantmessage", LLSDMap (Map.fromList [("message_params", LLSDMap (Map.fromList
            [ ("from_id", LLSDUUID who), ("from_name", LLSDString name)
            , ("message", LLSDString text), ("type", LLSDInteger 17) ]))])) ]
      yesTo tab = grid "ChatterBoxSessionStartReply"
        [("success", LLSDBool True), ("temp_session_id", LLSDUUID tab), ("session_id", LLSDUUID tab)]
      yes = yesTo builders
      -- A no names the chat by temp_session_id only.
      noTo tab = grid "ChatterBoxSessionStartReply"
        [("success", LLSDBool False), ("temp_session_id", LLSDUUID tab), ("error", LLSDString "generic")]
      expect what wanted = do
        got <- sent
        gateAssert ("groupchat." ++ what ++ ": " ++ show got) (got == wanted)
      expectLineIn tab what wanted = do
        got <- (\ls -> if null ls then ("", "") else last ls) <$> linesIn tab
        gateAssert ("groupchat." ++ what ++ ": " ++ show got) (got == wanted)
      expectLine = expectLineIn builders

  -- Ada writes, we answer twice before the grid has let us in.
  invite builders ada "Ada Resident" "Anyone here?"
  typeInTab builders "Hello"
  expect "first-line-asks-to-be-let-in" [start]
  typeInTab builders "One more"
  expect "one-start-only" []
  expectLine "tab-shows-the-line" ("You", "One more")
  yes
  expect "nothing-goes-out-off-the-render-thread" []
  frame []
  expect "waiting-lines-go-out-in-order" [said "Hello", said "One more"]
  typeInTab builders "Third"
  expect "in-the-chat-a-line-goes-at-once" [said "Third"]
  frame []
  expect "nothing-twice" []

  -- The grid sends our own line back to us, as Linden's viewer expects: no second copy, no toast.
  before <- tabLines
  toastsBefore <- length <$> readIORef (gsToasts gs)
  wireInstantMessage gs quiet quiet (uuidBytes us) key (uuidToString us) "Gate Resident" "Third" 17
  invite builders us "Gate Resident" "Third"
  after <- tabLines
  toastsAfter <- length <$> readIORef (gsToasts gs)
  gateAssert "groupchat.own-line-shown-twice" (before == after && toastsBefore == toastsAfter)
  typeInTab builders "Fourth"
  expect "own-line-is-no-invitation" [said "Fourth"]

  -- Somebody's line as an INVITATION: the grid does not count us in the chat (any more).
  invite builders ada "Ada Resident" "Still here?"
  typeInTab builders "Yes"
  expect "after-an-invitation-the-start-goes-first" [start]
  -- The grid says no.
  noTo builders
  expectLine "a-no-is-said" ("System", "This group's chat could not be opened. Your message was not sent.")
  frame []
  expect "after-a-no-nothing-goes-out" []

  -- The grid says nothing for 30 seconds.
  typeInTab builders "Hello again"
  typeInTab builders "And again"
  expect "after-a-no-the-next-line-asks-again" [start]
  now <- getMonotonicTime
  groupChatTick gs actions "Gate Resident" (now + 25)
  expectLine "still-waiting" ("You", "And again")
  groupChatTick gs actions "Gate Resident" (now + 31)
  expectLine "silence-is-said" ("System", "This group's chat did not answer. Your last 2 messages were not sent.")
  yes                                 -- too late: we are in, the lines are gone and were said to be
  frame []
  expect "after-silence-nothing-goes-out" []

  -- The grid refuses a line we did send.
  typeInTab builders "Fifth"
  expect "late-yes-counts" [said "Fifth"]
  grid "ChatterBoxSessionEventReply"
    [ ("session_id", LLSDUUID builders), ("event", LLSDString "message"), ("success", LLSDBool True) ]
  expectLine "a-taken-line-needs-no-word" ("You", "Fifth")
  grid "ChatterBoxSessionEventReply"
    [ ("session_id", LLSDUUID builders), ("event", LLSDString "message"), ("success", LLSDBool False)
    , ("error", LLSDString "generic") ]
  expectLine "a-refused-line-is-said" ("System", "Your message did not reach the group. Please send it again.")
  -- The Group Chat panel's own box takes the same way.
  openPanelTab builders
  typeInPanel "Fifth"
  expect "panel-box-asks-too" [start]
  yes
  frame []
  expect "panel-line-goes-out" [said "Fifth"]

  -- /groupim opens a chat (start, no line); a second time it only shows it.
  forM_ [1, 2 :: Int] $ \_ -> do
    setInputBuf 1001 "/groupim Gate Ravens"
    frame [TextChanged 1001]
  expect "opening-twice-starts-once" [(ravens, 15, "")]
  yesTo ravens
  listed <- Map.member (uuidBytes ravens) <$> readIORef (gsGroupChatSessions gs)
  gateAssert "groupchat.an-open-chat-is-not-in-the-panel" listed

  -- A chat between several people has no group to start: the line goes out as it always did.
  invite party ada "Ada Resident" "Hi both"
  typeInTab party "Hi"
  expect "chat-with-several-people-as-before" [(party, 17, "Hi")]

  -- Two groups' tabs side by side, one before and one after every other chat.  What is typed in one of them never leaves
  -- with the other one's ID, whichever of them the grid answers first.
  let owls = testUuid 0x01
      finches = testUuid 0xE0
  modifyIORef' (gsGroups gs) (++ [grp "Gate Owls" owls, grp "Gate Finches" finches])
  invite owls ada "Ada Resident" "Hoo"
  invite finches ada "Ada Resident" "Tweet"
  typeInTab owls "Owl one"
  typeInTab finches "Finch one"
  expect "two-groups-one-start-each" [(owls, 15, ""), (finches, 15, "")]
  typeInTab owls "Owl two"
  typeInTab finches "Finch two"
  yesTo finches
  frame []
  expect "a-yes-frees-its-own-lines-only" [(finches, 17, "Finch one"), (finches, 17, "Finch two")]
  typeInTab owls "Owl three"
  typeInTab finches "Finch three"
  expect "one-open-one-waiting" [(finches, 17, "Finch three")]
  yesTo owls
  frame []
  expect "the-other-yes-frees-the-other-lines" [(owls, 17, "Owl one"), (owls, 17, "Owl two"), (owls, 17, "Owl three")]
  -- Both ask again; the last one asked is answered first, with a no.
  invite owls ada "Ada Resident" "Hoo"
  invite finches ada "Ada Resident" "Tweet"
  typeInTab owls "Owl four"
  typeInTab finches "Finch four"
  expect "two-invitations-two-starts" [(owls, 15, ""), (finches, 15, "")]
  noTo finches
  yesTo owls
  frame []
  expect "a-no-drops-its-own-lines-only" [(owls, 17, "Owl four")]
  expectLineIn finches "a-no-is-said-in-its-own-tab"
    ("System", "This group's chat could not be opened. Your message was not sent.")
  expectLineIn owls "the-other-tab-says-nothing" ("You", "Owl four")
  openPanelTab owls
  typeInPanel "Owl five"
  expect "panel-box-goes-to-its-open-tab" [(owls, 17, "Owl five")]

  -- Once we are in, the grid names everybody who is in the chat, and later each one who comes or goes.  That fills the
  -- panel's list of people and writes nothing into the talk: 300 people were 300 lines, and the real ones were gone.
  let person n = uuidToString (LLUUID (BS.pack ([fromIntegral (n `div` 256 :: Int), fromIntegral (n `mod` 256)] ++ replicate 14 0xAB)))
      crowd = map person [1 .. 300]
      moves tab move people = grid "ChatterBoxSessionAgentListUpdates"
        [ ("session_id", LLSDUUID tab)
        , ("agent_updates", LLSDMap (Map.fromList
            [ (p, LLSDMap (Map.fromList [("transition", LLSDString move)])) | p <- people ])) ]
      peopleIn tab = maybe 0 (Map.size . gcParticipantIds) . Map.lookup (uuidBytes tab) <$> readIORef (gsGroupChatSessions gs)
      unreadIn tab = maybe 0 isUnread . Map.lookup (uuidBytes tab) <$> readIORef (gsIMSessions gs)
  writeIORef (gsActiveIMTab gs) (Just (uuidBytes owls))
  talk <- linesIn finches
  unread <- unreadIn finches
  modifyIORef' (gsNameCache gs) (Map.insert (person 7) "Known Resident")
  moves finches "ENTER" crowd
  asked <- readIORef askedRef
  gateAssert ("groupchat.names-we-lack-are-asked-for: " ++ show (length asked))
    (sort (map uuidToString asked) == sort (filter (/= person 7) crowd))
  peopleIn finches >>= \n -> gateAssert ("groupchat.everybody-is-in-the-list: " ++ show n) (n == 300)
  linesIn finches >>= \ls -> gateAssert ("groupchat.who-comes-is-no-line-in-the-talk: " ++ show (length ls - length talk))
    (ls == talk)
  moves finches "LEAVE" (take 299 crowd)
  askedLater <- length <$> readIORef askedRef
  gateAssert ("groupchat.who-leaves-needs-no-name: " ++ show askedLater) (askedLater == 299)
  peopleIn finches >>= \n -> gateAssert ("groupchat.who-left-is-off-the-list: " ++ show n) (n == 1)
  linesIn finches >>= \ls -> gateAssert "groupchat.who-leaves-is-no-line-in-the-talk" (ls == talk)
  unreadIn finches >>= \n -> gateAssert ("groupchat.people-count-as-unread: " ++ show (n, unread)) (n == unread)
  -- Our tab of a chat is closed, its people still come and go: the tab stays closed.
  modifyIORef' (gsIMSessions gs) (Map.delete (uuidBytes finches))
  moves finches "ENTER" (take 1 crowd)
  tabBack <- Map.member (uuidBytes finches) <$> readIORef (gsIMSessions gs)
  gateAssert "groupchat.a-closed-tab-opened-again" (not tabBack)
  putStrLn "GROUP_CHAT_GATE PASS start=once lines=wait+in-order no=said silence=said refused=said own-line=once several=as-before two-groups=own-id"

-- Friends / IM teleport-control gate ---------------------------------------

-- [SEED404] C2 (lane-GUI 2026-12-17, Envy GO): the TP's dest-child retire is PIN_SEQ before the root's
-- connect. Source-order row over handleLivePendingTeleport (comment lines dropped): retireDestChild, then
-- the circuit-alive flip (it starts every child dying, and a dying child's queue sends done=true from a
-- finally), then openUdpCircuit, then the "[TP] Phase 3: connected" line; each exactly once. NEG: the same
-- checker on a copy with the retire moved past the connect line must refuse it. Plus endpointFromDotted,
-- the TeleportFinish endpoint in the child offer's encoding. The live order (log lines, per TP) is the
-- oracle reader's row; this row stops a later edit from moving the call.
tpDestRetireSuite :: FilePath -> IO ()
tpDestRetireSuite root = do
  src <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "TeleportHandler.hs")
  let body = tpLiveBody src
  gateAssert "tp_dest_retire.body: handleLivePendingTeleport not found in src/Viewer/TeleportHandler.hs"
    (length body > 2000)
  forM_ tpRetireMarks $ \m ->
    gateAssert ("tp_dest_retire.once: " ++ show m ++ " occurs " ++ show (tpOccurrences m body) ++ " times, want 1")
      (tpOccurrences m body == 1)
  gateAssert "tp_dest_retire.order: want retireDestChild < circuit-alive flip < openUdpCircuit < Phase 3 connected"
    (tpRetireOrdered body)
  let retireCall = concat (take 1 tpRetireMarks)
      moved = tpRemoveFirst retireCall body ++ "\n" ++ retireCall
  gateAssert "tp_dest_retire.neg: the order checker accepted a retire placed after the connect line"
    (tpOccurrences retireCall moved == 1 && not (tpRetireOrdered moved))
  gateAssert "tp_dest_retire.endpoint: 10.0.0.1:13005"
    (CRS.endpointFromDotted "10.0.0.1" 13005 == Just (CRS.Endpoint 0x0A000001 13005))
  gateAssert "tp_dest_retire.endpoint: first octet most significant (216.82.1.2)"
    (CRS.endpointFromDotted "216.82.1.2" 12035
       == Just (CRS.Endpoint (216 * 16777216 + 82 * 65536 + 1 * 256 + 2) 12035))
  gateAssert "tp_dest_retire.endpoint: malformed hosts and port 0 refused"
    (all (== Nothing) [ CRS.endpointFromDotted h p
                      | (h, p) <- [ ("10.0.0", 13005), ("10.0.0.1.2", 13005), ("256.0.0.1", 13005)
                                  , ("10.0.0.-1", 13005), ("sim.example", 13005), ("10.0.0.1", 0) ] ])
  -- [SEED404] C3: a child of an EARLIER home whose long poll ends only after we arrived on its sim.
  let here = CRS.Endpoint 0x0A000001 13005
      there = CRS.Endpoint 0x0A000001 13006
  children <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "ChildRegions.hs")
  let retireBody = maybe "" (`drop` children) (tpFirstIndex "retireDestChild simIp simPort = do" children)
      marks = ["writeIORef rootDestRef (Just ep)", "xs<-M.toList <$> readIORef ref", "nothing to retire"]
      lateRows :: [(String, Bool)]
      lateRows =
        [ ( "a late child of the sim we went to must not release its queue"
          , CRS.releaseForbidden False (Just here) here )
        , ( "a retired destination child must not release its queue"
          , CRS.releaseForbidden True Nothing here && CRS.releaseForbidden True (Just there) here )
        , ( "a child of any other sim still releases its queue"
          , not (CRS.releaseForbidden False (Just there) here) && not (CRS.releaseForbidden False Nothing here) )
        , ( "the destination is written down before the child lookup"
          , case mapM (`tpFirstIndex` retireBody) marks of
              Just [a, b, c] -> a < b && b < c
              _ -> False )
        , ( "the child event queue asks releaseForbidden with the last destination"
          , tpOccurrences "runChildEQ http region url live (releaseForbidden <$> readIORef retired <*> readIORef rootDestRef" children == 1 )
        ]
      lateBad = [ name | (name, ok) <- lateRows, not ok ]
  gateAssert ("tp_dest_retire.late: " ++ show (length lateBad) ++ " of " ++ show (length lateRows) ++ " red: " ++ show lateBad)
    (null lateBad)
  putStrLn "TP_DEST_RETIRE_GATE PASS order=retire<alive-flip<openUdpCircuit<phase3-connected neg=refused endpoint=3/3 late=5/5"

-- [NO-END] The loop that listens to the region has no end by time while a person is logged in: both session starts (login, and
-- teleport or border) pass Nothing as its limit. They passed 86,400 s, and whoever stayed a day in one region was logged out.
-- What the limit does is tested on a real socket in udp-guard-selftest (G12-G14); this reads who passes one.
-- | [ANIM-LIMIT] The decoded animations have a limit by keys (their memory), not only by pieces. Found 2026-12-24 in a club log of
-- 12-20: 90 avatars, +712 MB in 11.5 minutes. Oldest out first; what is asked for again near the limit counts as new; what a
-- playback holds stays whole; the books (pieces, keys, order) are right after every kind of step.
animLimitSuite :: IO ()
animLimitSuite = do
  throttle <- newHttpThrottle
  let ident n = LLUUID (BS.pack (replicate 12 0 ++ [ fromIntegral (n `div` d) | d <- [16777216, 65536, 256, 1 :: Int] ]))
      asset keys = AnimAsset
        { aaPriority = 3, aaDuration = 1, aaLoopIn = 0, aaLoopOut = 1, aaLoop = True, aaEaseIn = 0, aaEaseOut = 0, aaHandPose = 0
        , aaJoints = [ JointAnim "mPelvis" (-1) [ RotKey (fromIntegral i) (Quaternion 1 (V3 0 0 0)) | i <- [1 .. keys :: Int] ] [] ] }
      admit c keys = mapM_ (\n -> markReady c (ident n) (asset keys))
      here c ns = filterM (fmap isJust . lookupAnimation c . ident) ns
      booksRight c = (\(kept, counted) -> kept == counted) <$> animCacheBooks c
      sizes c = (\((n, k, _), _) -> (n, k)) <$> animCacheBooks c
  -- By keys: 300 animations of 500 keys, room for 10,000 keys = the newest 20.
  byKeys <- newAnimCacheWith 8192 10000 throttle
  admit byKeys 500 [1 .. 300]
  left <- here byKeys [1 .. 300]
  size <- sizes byKeys
  gateAssert ("anim_limit.keys: 300 animations of 500 keys, room for 10,000; resident (pieces, keys) = " ++ show size)
    (size == (20, 10000) && left == [281 .. 300])
  -- What is asked for again goes last. 281 is the oldest; five new ones push out 282 to 286 instead. A resident animation is
  -- not fetched a second time (False).
  again <- requestAnimation byKeys "" (ident 281)
  admit byKeys 500 [301 .. 305]
  kept <- here byKeys [281 .. 305]
  gateAssert ("anim_limit.again: an animation that is asked for again must stay; left: " ++ show (again, kept))
    (not again && kept == 281 : [287 .. 305])
  -- A larger one takes the room of several; one that is larger than the limit is alone, and goes with the next.
  admit byKeys 2500 [400]
  mixed <- (,) <$> sizes byKeys <*> here byKeys [281, 287, 288, 289, 290, 291, 292, 400]
  admit byKeys 50000 [401]
  giant <- (,) <$> sizes byKeys <*> here byKeys [305, 400, 401]
  admit byKeys 500 [402]
  after <- (,) <$> sizes byKeys <*> here byKeys [401, 402]
  gateAssert ("anim_limit.giant: " ++ show (mixed, giant, after))
    (mixed == ((16, 10000), [281, 292, 400]) && giant == ((1, 50000), [401]) && after == ((1, 500), [402]))
  -- The same id twice is one piece; the books are right.
  admit byKeys 700 [402, 402, 403, 402]
  twice <- sizes byKeys
  right1 <- booksRight byKeys
  -- A playback's own copy stays whole while its animation is thrown out.
  held <- lookupAnimation byKeys (ident 402)
  admit byKeys 500 [500 .. 540]
  gone <- here byKeys [402, 403]
  let heldKeys = maybe 0 (sum . map (length . jaRotKeys) . aaJoints) held
  gateAssert ("anim_limit.books: twice " ++ show twice ++ " books " ++ show right1 ++ " held " ++ show heldKeys ++ " resident " ++ show gone)
    (twice == (2, 1400) && right1 && heldKeys == 700 && null gone)
  -- A failed one is no piece and is not thrown out; a teleport empties the cache, and it goes on working.
  _ <- requestAnimation byKeys "" (ident 900)
  failed <- waitFor (elem ("animEntries", 21) <$> animCacheCensus byKeys)
  admit byKeys 500 [600 .. 640]
  census <- animCacheCensus byKeys
  right2 <- booksRight byKeys
  _ <- retireAnimCacheAssets byKeys
  empty <- sizes byKeys
  admit byKeys 500 [700 .. 730]
  refilled <- (,) <$> sizes byKeys <*> booksRight byKeys
  gateAssert ("anim_limit.teleport: " ++ show (failed, census, right2, empty, refilled))
    (failed && census == [("animEntries", 21), ("animReady", 20), ("animKeysK", 10)] && right2 && empty == (0, 0) && refilled == ((20, 10000), True))
  -- The limit by pieces works as before, and without a key limit nothing goes.
  byCount <- newAnimCacheWith 100 maxBound throttle
  admit byCount 10 [1 .. 300]
  counted <- (,,) <$> sizes byCount <*> here byCount [1 .. 300] <*> booksRight byCount
  gateAssert ("anim_limit.pieces: " ++ show counted) (counted == ((100, 1000), [201 .. 300], True))
 where
  waitFor ask = go (100 :: Int)
    where go 0 = pure False
          go n = ask >>= \yes -> if yes then pure True else threadDelay 50000 >> go (n - 1)

loopEndSuite :: FilePath -> IO ()
loopEndSuite root = do
  starts <- fmap concat $ forM [["app", "OpenGirl.hs"], ["src", "Viewer", "TeleportHandler.hs"]] $ \path -> do
    src <- filter (/= '\r') . BSC.unpack <$> BS.readFile (foldl (</>) root path)
    pure [ dropWhile isSpace l | l <- lines src, "runReceiveLoop " `isInfixOf` l, not ("--" `isPrefixOf` dropWhile isSpace l) ]
  gateAssert ("loop_end.starts: want one start in each of the two files, got " ++ show starts) (length starts == 2)
  let limited = [ l | l <- starts, not (any (`isPrefixOf` l) ["runReceiveLoop udpCfg Nothing ", "runReceiveLoop (tcUdpCfg ctx) Nothing "]) ]
  gateAssert ("loop_end.limit: a session stops listening after a time: " ++ show limited) (null limited)
  putStrLn "LOOP_END_GATE PASS starts=2 limit=none"

tpRetireMarks :: [String]
tpRetireMarks =
  [ "retireDestChild tpSimIp tpSimPort"
  , "writeTVar (ucCircuitAlive (tcUdpCfg ctx)) False"
  , "openUdpCircuit tpSimIp"
  , "putStrLn \"[TP] Phase 3: connected" ]

-- | handleLivePendingTeleport's body up to the next top-level line, comment lines dropped.
tpLiveBody :: String -> String
tpLiveBody src =
  case break (isPrefixOf "handleLivePendingTeleport ctx = do") (lines src) of
    (_, start : rest) -> unlines (filter (not . isComment) (start : takeWhile inBody rest))
    _ -> ""
  where
    inBody l = case l of
      []      -> True
      (c : _) -> isSpace c || isPrefixOf "--" l
    isComment l = isPrefixOf "--" (dropWhile isSpace l)

tpOccurrences :: String -> String -> Int
tpOccurrences m s = length (filter (isPrefixOf m) (tails s))

tpFirstIndex :: String -> String -> Maybe Int
tpFirstIndex m s = lookup True (zip (map (isPrefixOf m) (tails s)) [0 ..])

tpRetireOrdered :: String -> Bool
tpRetireOrdered body = case mapM (`tpFirstIndex` body) tpRetireMarks of
  Just is -> and (zipWith (<) is (drop 1 is))
  Nothing -> False

tpRemoveFirst :: String -> String -> String
tpRemoveFirst m = go
  where
    go [] = []
    go t@(c : cs)
      | isPrefixOf m t = drop (length m) t
      | otherwise      = c : go cs

-- Render and dispatch the two outbound meanings independently. This stays
-- entirely in-process: request records ImprovedIM dialog 26, while offer is a
-- separate abstract action whose UDP StartLure bytes are covered above.
teleportControlsSuite :: IO ()
teleportControlsSuite = do
  let target = testUuid 0x60
      targetKey = uuidBytes target
      targetText = uuidToString target
      friend = FriendInfo
        { fiName = "Gate Friend"
        , fiOnline = True
        , fiRightsGiven = 0
        , fiRightsHas = 0
        }
      p2pSession = IMSession
        { isPartnerName = "Gate Friend"
        , isMessages = Seq.empty
        , isScrollBottom = False
        , isUnread = 0
        , isGroup = False
        , isWindowOpen = False
        , isTyping = False
        , isOurTyping = False
        , isMuted = False
        }
      groupTarget = testUuid 0x70
      groupSession = p2pSession
        { isPartnerName = "Gate Group"
        , isGroup = True
        }

  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsFriends guiState) (Map.singleton targetText friend)
  writeIORef (gsIMSessions guiState) (Map.singleton targetKey p2pSession)
  friendUI <- renderFriends guiState
  imUI <- renderIM guiState
  let friendBtn = fromIntegral . WidgetIds.friendButton 0 :: WidgetIds.FriendButton -> Word32   -- the only friend = slot 0
      imBtn = fromIntegral . WidgetIds.imButton 0 :: WidgetIds.IMButton -> Word32   -- the only conversation = slot 0
  -- 2026-10-28 (gate-green item 2): the owner's 09-27 GUI batch (e4f91fc89) moved these
  -- buttons to wrap-aware ButtonWrap and shortened the Friends labels to "Request TP" /
  -- "Offer TP" (Panels.hs renderFriend5); the IM buttons kept their labels but are
  -- ButtonWrap too.  The code is right and these expectations were old.  The group
  -- negatives below compared against the old Button form, so they could not fail.
  gateAssert "tp.controls.friends-request-visible"
    (ButtonWrap (friendBtn WidgetIds.FriendRequestTP) "Request TP##fr0" `elem` friendUI)
  gateAssert "tp.controls.friends-offer-visible"
    (ButtonWrap (friendBtn WidgetIds.FriendOfferTP) "Offer TP##fr0" `elem` friendUI)
  gateAssert "tp.controls.im-request-visible"
    (ButtonWrap (imBtn WidgetIds.IMRequestTP) "Request Teleport" `elem` imUI)
  gateAssert "tp.controls.im-offer-visible"
    (ButtonWrap (imBtn WidgetIds.IMOfferTP) "Offer Teleport" `elem` imUI)

  requestsRef <- newIORef ([] :: [(LLUUID, LLUUID, String, String, Int)])
  offersRef <- newIORef ([] :: [(LLUUID, String)])
  let actions = ViewerActions
        { vaSendIM = \toAgent sessionId fromName message dialog ->
            modifyIORef' requestsRef ((toAgent, sessionId, fromName, message, dialog) :)
        , vaOfferTeleport = \toAgent fromName ->
            modifyIORef' offersRef ((toAgent, fromName) :)
        }
  handleUIEvents guiState actions "Gate" "Resident"
    [ ButtonClicked (friendBtn WidgetIds.FriendRequestTP)
    , ButtonClicked (friendBtn WidgetIds.FriendOfferTP)
    , ButtonClicked (imBtn WidgetIds.IMRequestTP)
    , ButtonClicked (imBtn WidgetIds.IMOfferTP)
    ]
  requests <- readIORef requestsRef
  offers <- readIORef offersRef
  gateAssert "tp.controls.request-dialog-26"
    (requests == replicate 2 (target, target, "Gate Resident", "", 26))
  gateAssert "tp.controls.offer-distinct-action"
    (offers == replicate 2 (target, "Gate Resident"))

  -- Negative control: group IMs render and dispatch neither P2P teleport action.
  groupState <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsIMSessions groupState)
    (Map.singleton (uuidBytes groupTarget) groupSession)
  groupUI <- renderIM groupState
  gateAssert "tp.controls.group-request-hidden"
    (ButtonWrap (imBtn WidgetIds.IMRequestTP) "Request Teleport" `notElem` groupUI)
  gateAssert "tp.controls.group-offer-hidden"
    (ButtonWrap (imBtn WidgetIds.IMOfferTP) "Offer Teleport" `notElem` groupUI)
  handleUIEvents groupState actions "Gate" "Resident"
    [ ButtonClicked (imBtn WidgetIds.IMRequestTP)
    , ButtonClicked (imBtn WidgetIds.IMOfferTP)
    ]
  gateAssert "tp.controls.group-negative-request"
    =<< ((== requests) <$> readIORef requestsRef)
  gateAssert "tp.controls.group-negative-offer"
    =<< ((== offers) <$> readIORef offersRef)
  putStrLn "TP_CONTROLS_GATE PASS friends=request+offer im=request+offer request=dialog26 offer=distinct group=hidden viewers=0"

  -- c5 (lane-BUG 2026-11-23): /tp lands only on an EXACT region name (any case). The first known
  -- region whose name CONTAINED the text used to win: "/tp Dore" landed in DoReMiFaSoL (LOGIN 2).
  -- The reply stage (CallbackWiring's MapBlockReply) is not callable here: its picker runs on
  -- reply-shaped fixtures. PLANT: the old first-infix rule over the same fixtures, printed.
  let doremi = MapRegionInfo 1000 1000 "DoReMiFaSoL" 0 0 0
      dore = MapRegionInfo 1001 1000 "Dore" 0 0 0
      doreHandle = gridToRegionHandle 1001 1000
      seedRegions st rs = writeIORef (wmsRegions (gsWorldMap st))
        (Map.fromList [((mriGridX r, mriGridY r), r) | r <- rs])
  tpRef <- newIORef []
  tpSearchRef <- newIORef []
  let tpActions = ViewerActions
        { vaTeleportToRegion = \h x y z -> modifyIORef' tpRef ((h, x, y, z) :)
        , vaSearchMapName = \r -> modifyIORef' tpSearchRef (r :)
        }
      typeTp st line = do
        setInputBuf 1001 line
        handleUIEvents st tpActions "Gate" "Resident" [TextChanged 1001]
      mapCentre st = (,) <$> readIORef (wmsCenterX (gsWorldMap st)) <*> readIORef (wmsCenterY (gsWorldMap st))
  infixState <- newGUIStateWith PanelSpec.defaultPanelState
  seedRegions infixState [doremi]
  typeTp infixState "/tp Dore"
  infixTps <- readIORef tpRef
  infixSearch <- readIORef tpSearchRef
  infixPending <- readIORef (wmsPendingTeleport (gsWorldMap infixState))
  gateAssert ("tp.exact.local-infix-searches: " ++ show (infixTps, infixSearch, infixPending))
    (null infixTps && infixSearch == ["Dore"] && fmap mapWishPlace infixPending == Just ("Dore", 128, 128, 30))
  exactState <- newGUIStateWith PanelSpec.defaultPanelState
  seedRegions exactState [doremi, dore]
  typeTp exactState "/tp Dore"
  exactTps <- readIORef tpRef
  exactSearch <- readIORef tpSearchRef
  gateAssert ("tp.exact.local-exact-teleports: " ++ show (exactTps, exactSearch))
    (exactTps == [(doreHandle, 128, 128, 30)] && exactSearch == ["Dore"])
  let blockName (_, _, n) = n
      blocks1 = [(1000 :: Int, 1000 :: Int, "DoReMiFaSoL" :: T.Text)]
      blocks2 = blocks1 ++ [(1001, 1000, "Dore")]
      pickedName p = case p of
        RegionExact b -> "exact " ++ T.unpack (blockName b)
        RegionSuggest bs -> "suggest " ++ intercalate "," (map (T.unpack . blockName) bs)
        RegionNone -> "none"
      oldFirstInfix q bs = listToMaybe [b | b <- bs, T.toLower q `T.isInfixOf` T.toLower (blockName b)]
  gateAssert "tp.exact.reply-exact" (pickedName (pickRegionByName "Dore" blockName blocks2) == "exact Dore")
  gateAssert "tp.exact.reply-case-space" (pickedName (pickRegionByName "dore " blockName blocks2) == "exact Dore")
  gateAssert "tp.exact.reply-infix-suggests"
    (pickedName (pickRegionByName "Dore" blockName blocks1) == "suggest DoReMiFaSoL")
  gateAssert "tp.exact.reply-empty-none" (pickedName (pickRegionByName "Dore" blockName (take 0 blocks1)) == "none")
  let suggestLine = didYouMeanLine "Dore" ["DoReMiFaSoL"]
  gateAssert ("tp.exact.suggest-line: " ++ suggestLine)
    (suggestLine == "[Teleport] 'Dore' didn't match a region name exactly, so I'm not teleporting. Did you mean: DoReMiFaSoL?")
  let plant = fmap blockName (oldFirstInfix "Dore" blocks2)
  putStrLn ("tp.exact.plant old-first-infix over [DoReMiFaSoL, Dore] picks " ++ show plant)
  gateAssert "tp.exact.plant-old-rule-picks-wrong" (plant == Just "DoReMiFaSoL")
  putStrLn "TP_EXACT_GATE PASS local-infix=search local-exact=tp reply-exact=Dore reply-infix=suggest plant-infix=DoReMiFaSoL"

  -- SEARCH-TP (owner 12-13, lane-GUI): in Search a click on a place or event NAME selects it and
  -- loads its details; it NEVER teleports. Only the detail pane's Teleport (23302) moves the avatar.
  -- NEG: name clicks = 0 teleports and nothing armed for later; one Teleport press = 1 teleport.
  -- The old click (EventHandlers.hs:2509-2519 on 66a563b03) teleported at once when the details
  -- were loaded and armed an auto-teleport when they were not: it fails places-click-loaded and
  -- places-click-asks. Teleport also refuses a detail left over from another row.
  srchTps <- newIORef []
  srchParcelAsks <- newIORef ([] :: [LLUUID])
  srchEventAsks <- newIORef ([] :: [Word32])
  srchState <- newGUIStateWith PanelSpec.defaultPanelState
  let srchActions = ViewerActions
        { vaTeleportToRegion = \h x y z -> modifyIORef' srchTps ((h, x, y, z) :)
        , vaRequestParcelInfo = \u -> modifyIORef' srchParcelAsks (u :)
        , vaRequestEventInfo = \e -> modifyIORef' srchEventAsks (e :)
        }
      srchPls = gsPlacesSearch srchState
      srchEss = gsEventSearch srchState
      parcelOf n = T.pack (uuidToString (testUuid n))
      placeRow n nm = PlacesSearchResult
        { plsrParcelID = parcelOf n, plsrName = nm, plsrDwell = 0, plsrForSale = False, plsrAuction = False }
      placeDetail n = PlaceDetail
        { pdParcelID = parcelOf n, pdName = "Gate Place", pdDesc = "", pdSimName = "Gate Isle"
        , pdSnapshotID = "", pdGlobalX = 256100, pdGlobalY = 256306, pdGlobalZ = 30, pdTraffic = 0
        , pdArea = 512, pdSalePrice = 0, pdOwnerID = "", pdFlags = 0 }
      eventRow eid = EventSearchResult
        { esrEventID = eid, esrName = "Gate Party", esrDate = "", esrUnixTime = 0, esrEventFlags = 0
        , esrOwnerID = "" }
      eventDetail eid = EventDetail
        { edEventID = eid, edCreator = "", edName = "Gate Party", edCategory = "", edDesc = "", edDate = ""
        , edDateUTC = 0, edDuration = 3600, edCover = 0, edAmount = 0, edSimName = "Gate Isle"
        , edGlobalX = 256010, edGlobalY = 256276, edGlobalZ = 25, edEventFlags = 0 }
      srchPress b = handleUIEvents srchState srchActions "Gate" "Resident" [ButtonClicked b]
      srchArmed = (,) <$> readIORef (plssAutoTeleport srchPls) <*> readIORef (essAutoTeleport srchEss)
      srchSnap = (,,,) <$> (length <$> readIORef srchTps) <*> readIORef srchParcelAsks
                       <*> readIORef srchEventAsks <*> srchArmed
      placeTp = (gridToRegionHandle 1000 1001, 100, 50, 30)
      eventTp = (gridToRegionHandle 1000 1001, 10, 20, 25)
  writeIORef (ussActiveTab (gsUnifiedSearch srchState)) SearchPlaces
  writeIORef (plssResults srchPls) (Seq.fromList [placeRow 71 "Gate Place", placeRow 72 "Other Place"])
  srchPress 23100                                  -- name click, details not in yet
  s1 <- srchSnap
  sel1 <- readIORef (plssSelectedIdx srchPls)
  gateAssert ("search.tp.places-click-asks: " ++ show (s1, sel1))
    (s1 == (0, [testUuid 71], [], (False, False)) && sel1 == Just 0)
  writeIORef (plssPlaceDetail srchPls) (Just (placeDetail 71))   -- the reply came in
  srchPress 23100                                  -- name click again, details shown
  s2 <- srchSnap
  gateAssert ("search.tp.places-click-loaded: " ++ show s2) (s2 == (0, [testUuid 71], [], (False, False)))
  srchPress 23302                                  -- Teleport
  tps3 <- readIORef srchTps
  gateAssert ("search.tp.places-teleport-press: " ++ show tps3) (tps3 == [placeTp])
  srchPress 23101                                  -- select another row; a late reply for row 1 lands
  writeIORef (plssPlaceDetail srchPls) (Just (placeDetail 71))
  srchPress 23302                                  -- Teleport must go to row 2, not row 1's detail
  s4 <- srchSnap
  gateAssert ("search.tp.places-stale-detail-refused: " ++ show s4)
    (s4 == (1, [testUuid 72, testUuid 72, testUuid 71], [], (True, False)))
  srchPress 23100                                  -- a name click cancels the armed Teleport
  s5 <- srchSnap
  gateAssert ("search.tp.places-click-disarms: " ++ show s5) (s5 == (1, [testUuid 72, testUuid 72, testUuid 71], [], (False, False)))
  writeIORef (ussActiveTab (gsUnifiedSearch srchState)) SearchEvents
  writeIORef (essResults srchEss) (Seq.fromList [eventRow 501])
  srchPress 23100
  s6 <- srchSnap
  selEv <- readIORef (essSelectedEvent srchEss)
  gateAssert ("search.tp.events-click-asks: " ++ show (s6, selEv))
    (s6 == (1, [testUuid 72, testUuid 72, testUuid 71], [501], (False, False)) && selEv == Just 501)
  writeIORef (essEventDetail srchEss) (Just (eventDetail 501))
  srchPress 23100
  s7 <- srchSnap
  gateAssert ("search.tp.events-click-loaded: " ++ show s7) (s7 == (1, [testUuid 72, testUuid 72, testUuid 71], [501], (False, False)))
  srchPress 23302
  tps8 <- readIORef srchTps
  gateAssert ("search.tp.events-teleport-press: " ++ show tps8) (tps8 == [eventTp, placeTp])
  putStrLn "SEARCH_TP_GATE PASS name-click=0-teleports+details-asked teleport-press=1 stale-detail=refused click-disarms"

  -- c5 map search (Envy ruling 10:28): /map and the search box centre on the exact name first, else
  -- the first name containing the text, as before. They never teleport.
  slashMapState <- newGUIStateWith PanelSpec.defaultPanelState
  seedRegions slashMapState [doremi, dore]
  typeTp slashMapState "/map Dore"
  slashExact <- mapCentre slashMapState
  seedRegions slashMapState [doremi]
  typeTp slashMapState "/map Dore"
  slashInfix <- mapCentre slashMapState
  boxState <- newGUIStateWith PanelSpec.defaultPanelState
  seedRegions boxState [doremi, dore]
  setInputBuf 18010 "Dore"
  handleUIEvents boxState tpActions "Gate" "Resident" [ButtonClicked 18011]
  boxExact <- mapCentre boxState
  mapTps <- readIORef tpRef
  gateAssert ("tp.exact.map-slash-exact: " ++ show slashExact) (slashExact == (1001, 1000))
  gateAssert ("tp.exact.map-slash-infix-fallback: " ++ show slashInfix) (slashInfix == (1000, 1000))
  gateAssert ("tp.exact.map-box-exact: " ++ show boxExact) (boxExact == (1001, 1000))
  gateAssert "tp.exact.map-never-teleports" (mapTps == exactTps)
  putStrLn "MAP_EXACT_GATE PASS slash-map-exact=Dore slash-map-infix=DoReMiFaSoL box-exact=Dore tp=0"

  -- A8 (alpha 2026-11-10): Remove asks once more. Click 1 only arms (friend kept, the row reads
  -- "Sure? Remove <name>"); click 2 removes, once the question could be read (0.7 s): a double click only arms.
  -- NEG: the unarmed label is plain "Remove".
  removedRef <- newIORef ([] :: [LLUUID])
  let rmActions = ViewerActions { vaRemoveFriend = \u -> modifyIORef' removedRef (u :) }
      removeBtn = friendBtn WidgetIds.FriendRemove
  gateAssert "friends.remove.unarmed-label" (ButtonWrap removeBtn "Remove##fr0" `elem` friendUI)
  rmState <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsFriends rmState) (Map.singleton targetText friend)
  _ <- renderFriends rmState   -- drawing gives the person their buttons
  handleUIEvents rmState rmActions "Gate" "Resident" [ButtonClicked removeBtn, ButtonClicked removeBtn]
  removed1 <- readIORef removedRef
  kept1 <- Map.member targetText <$> readIORef (gsFriends rmState)
  armedUI <- renderFriends rmState
  gateAssert "friends.remove.first-click-only-arms" (null removed1 && kept1)
  gateAssert "friends.remove.armed-label" (ButtonWrap removeBtn "Sure? Remove Gate Friend##fr0" `elem` armedUI)
  threadDelay 800000
  handleUIEvents rmState rmActions "Gate" "Resident" [ButtonClicked removeBtn]
  removed2 <- readIORef removedRef
  kept2 <- Map.member targetText <$> readIORef (gsFriends rmState)
  gateAssert "friends.remove.second-click-removes" (removed2 == [target] && not kept2)
  putStrLn "FRIEND_REMOVE_GATE PASS click1=armed(kept) click2=removed label=Sure?"

-- [RLV-IGNORED] A script that asks which rules this viewer ignores gets the list (@versionnumbl, @getblacklist[:part]), in the
-- form of the public RLV API page. The plain version answers stay what they were.
rlvAnswersSuite :: IO ()
rlvAnswersSuite = do
  st <- newRLVStateData
  let ask line = processRLVMessage st line (T.pack (uuidToString (testUuid 0x61))) "collar"
      ignored = RLVState.rlvIgnoredRules
      variant n = any (`T.isSuffixOf` n) ["_sec", "_except"]
  gateAssert "rlv.answers.page-example"
    (RLV.rlvBlacklistAnswer (Just "2080000") ["sendim", "recvim"] == "2080000,sendim,recvim")
  plain <- mapM ask ["@version=2222", "@versionnew=2222", "@versionnum=2222"]
  gateAssert ("rlv.answers.version-unchanged: " ++ show plain)
    (plain == [["RestrainedLove viewer v3.4.1 (OpenGirl)"], ["RestrainedLove viewer v3.4.1 (OpenGirl)"], ["3040100"]])
  -- The whole list is longer than a chat line: whole names only, and every rule that is not a variant of another is there.
  let whole label said = do
        let names = concatMap (T.splitOn ",") said
        gateAssert ("rlv.answers." ++ label ++ ": " ++ show (length names, map T.length said))
          (length said == 1 && all ((<= 1023) . T.length) said && names == take (length names) ignored
            && all (`elem` names) (filter (not . variant) ignored))
  numbered <- ask "@versionnumbl=2222"
  gateAssert ("rlv.answers.versionnumbl: " ++ show (map (T.take 30) numbered))
    (map (T.take 14) numbered == ["3040100,tploc,"])
  whole "versionnumbl-list" (map (T.drop 8) numbered)
  ask "@getblacklist=2222" >>= whole "getblacklist"
  touch <- ask "@getblacklist:touch=2222"
  gateAssert ("rlv.answers.filter: " ++ show touch)
    (touch == [T.intercalate "," (filter ("touch" `T.isInfixOf`) ignored)] && "touchfar" `T.isInfixOf` T.concat touch)
  capitals <- ask "@getblacklist:SendIM=2222"
  gateAssert ("rlv.answers.filter-capitals: " ++ show capitals) (capitals == ["sendim,sendimto,sendim_sec"])
  applied <- ask "@getblacklist:sendchat=2222"
  gateAssert ("rlv.answers.applied-rule-is-not-ignored: " ++ show applied) (all T.null applied)
  putStrLn ("RLV_ANSWERS_GATE PASS ignored=" ++ show (length ignored) ++ " line<=1023 filter=part versions=unchanged")

-- [CMD-SPOKEN] The chat box SAYS a line that no command case knows, slash and all (gestures start with a slash too).
-- So a command whose case can never match tells everyone nearby what was typed.  "/offerfriend name" and "/viewnote
-- name" did that from their first day (2026-03-06 and 03-13): each compared one letter too few; found live 12-22.
-- Every command the help window lists is typed here as it stands there, and none of them may be said.
chatCommandsSuite :: IO ()
chatCommandsSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  saidRef <- newIORef ([] :: [(Int, Int, String)])
  offerRef <- newIORef ([] :: [(LLUUID, String)])
  struckRef <- newIORef ([] :: [String])   -- [TRIM] whoever was ejected, banned, frozen or offered a teleport
  -- Only these actions exist.  A command that asks for any other one ends with "missing field": its case was
  -- found, and that is all the first part asks.
  let actions = ViewerActions
        { vaSendChat = \kind channel line -> modifyIORef' saidRef ((kind, channel, line) :)
        , vaOfferFriendship = \who myName -> modifyIORef' offerRef ((who, myName) :)
        , vaEjectUser = \_ -> modifyIORef' struckRef ("eject" :)
        , vaEstBan = \_ -> modifyIORef' struckRef ("ban" :)
        , vaFreezeUser = \_ _ -> modifyIORef' struckRef ("freeze" :)
        , vaOfferTeleport = \_ _ -> modifyIORef' struckRef ("teleport" :)
        }
      typedIn :: GUIState -> String -> IO [(Int, Int, String)]
      typedIn state line = do
        writeIORef saidRef []
        _ <- try (handleChatInput state actions "Gate Resident" line) :: IO (Either SomeException ())
        reverse <$> readIORef saidRef
      typed = typedIn gs
      unknown = "/nosuchcommand Bob" :: String
      speaks = ["/shout msg", "/whisper msg", "/me action", "/N message", "//message"] :: [String]
  writeIORef (gsCommandsOpen gs) True
  window <- renderCommandsDialog gs
  let listed = [ T.unpack t | UIText t <- window, "/" `T.isPrefixOf` t ]
  gateAssert ("chat_commands.help-window-read: " ++ show (length listed))
    (length listed > 100 && all (`elem` listed) (["/offerfriend name", "/viewnote name"] ++ speaks))
  -- The witness, before and after: a line nobody knows IS said, so a command without a case shows up below.
  before <- typed unknown
  gateAssert ("chat_commands.unknown-line-is-said: " ++ show before) (before == [(1, 0, unknown)])
  -- The four that are meant to speak say what follows them ("/me" goes out whole, that is the grid's own form).
  forM_ [ ("/shout hello", (2, 0, "hello")), ("/whisper hello", (3, 0, "hello"))
        , ("/me waves", (1, 0, "/me waves")), ("/5 hello", (1, 5, "hello")) ] $ \(line, want) -> do
    said <- typed line
    gateAssert ("chat_commands.speaks: " ++ show (line, said)) (said == [want])
  -- A row like "/map [region]" works without its argument too.
  let rows = concat [ row : [ takeWhile (/= ' ') row | '[' `elem` row ] | row <- listed, row `notElem` speaks ]
  leaks <- fmap concat $ forM rows $ \row -> do
    said <- typed row
    pure [ row | not (null said) ]
  gateAssert ("chat_commands.said-in-public: " ++ show leaks) (null leaks)
  -- [ANYCASE] The same commands in capitals: "/HELP" was said to everyone nearby (found 2026-12-22).
  let capitals row = let (word, rest) = break (== ' ') row in map toUpper word ++ rest
  leaksBig <- fmap concat $ forM (rows ++ ["/tp HOME", "/clear CONSOLE", "/clear IM", "/layout LIST", "/layout SAVE Gate"]) $ \row -> do
    big <- typed (capitals row)
    pure [ row | not (null big) ]
  gateAssert ("chat_commands.said-in-capitals: " ++ show leaksBig) (null leaksBig)
  -- What we do not know goes out letter for letter as typed: a gesture's or an object's word, a channel.
  forM_ [ ("/SHOUT Hello You", (2, 0, "Hello You")), ("/Whisper Hello", (3, 0, "Hello")), ("/ME Waves", (1, 0, "/me Waves"))
        , ("/5 HELLO You", (1, 5, "HELLO You")), ("/NoSuchCommand Bob", (1, 0, "/NoSuchCommand Bob"))
        , ("/Dance", (1, 0, "/Dance")), ("/HELPME", (1, 0, "/HELPME")), ("HELP Me", (1, 0, "HELP Me")), ("/Time to go", (1, 0, "/Time to go")) ] $ \(line, want) -> do
    out <- typed line
    gateAssert ("chat_commands.letters-kept: " ++ show (line, out)) (out == [want])
  -- [TRIM] Blanks around a line are not part of it, and a line without its second half is answered here, not said.  One
  -- person is nearby: an empty name fits everybody, so "/eject " with an early Enter ejected her.
  gs3 <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsNearby gs3)
    [ NearbyAvatar { naUUID = T.pack (uuidToString (testUuid 0x30)), naName = "Anna Lee", naX = 0, naY = 0, naZ = 0 } ]
  let silent = [ "/help ", " /help", "/help\n", "\t/HELP ", "/mute\tNobody", "/anim", "/ANIM", "/anim ", "/SHOUT", "/me ", "/layout save "
               , "/1", "/1 ", "/-5 ", "   ", "\n", "/eject ", "/eject", "/estban  ", "/freeze\n", "/tpoffer ", "/tphere " ] :: [String]
      heard = [ (" /1 secret ", (1, 1, "secret")), ("  hello  ", (1, 0, "hello")), ("hello\nyou\n", (1, 0, "hello\nyou"))
              , ("/shout  Hi ", (2, 0, " Hi")), ("/me\tWaves", (1, 0, "/me Waves")), (" /NoSuchCommand Bob ", (1, 0, "/NoSuchCommand Bob")) ]
  blanks <- fmap concat $ forM ([ (line, []) | line <- silent ] ++ [ (line, [want]) | (line, want) <- heard ]) $ \(line, want) -> do
    writeIORef struckRef []
    out <- typedIn gs3 line
    struck <- readIORef struckRef
    pure [ (line, out, struck) | out /= want || not (null struck) ]
  gateAssert ("chat_commands.blanks-around: " ++ show blanks) (null blanks)
  answers <- map cmMessage . toList <$> readIORef (gsChatMessages gs3)
  let owed = [ "/anim needs something after it, see /help. Nobody else heard this."
             , "/layout save needs something after it, see /help. Nobody else heard this.", "/1 is a channel without any words after it. Nobody else heard this." ]
  gateAssert ("chat_commands.unfinished-is-answered: " ++ show (filter (`notElem` answers) owed)) (all (`elem` answers) owed)
  after <- typed unknown
  gateAssert ("chat_commands.unknown-line-is-said-after: " ++ show after) (after == [(1, 0, unknown)])
  -- What the two do, on a fresh state.  An offer goes to the one person the name fits, never to the first of several.
  gs2 <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsNearby gs2)
    [ NearbyAvatar { naUUID = T.pack (uuidToString (testUuid n)), naName = name, naX = 0, naY = 0, naZ = 0 }
    | (name, n) <- [("Anna Lee", 0x30), ("Bob Builder", 0x40), ("Bobby Tables", 0x50)] ]
  writeIORef offerRef []
  saidOffers <- concat <$> mapM (typedIn gs2) ["/offerfriend bob", "/offerfriend Nobody", "/offerfriend bob builder"]
  offers <- readIORef offerRef
  gateAssert ("chat_commands.offerfriend: " ++ show (length offers, saidOffers))
    (offers == [(testUuid 0x40, "Gate Resident")] && null saidOffers)
  saidNotes <- concat <$> mapM (typedIn gs2) ["/NOTE Bob Builder owes me a Hat", "/ViewNote builder"]
  shown <- map cmMessage . toList <$> readIORef (gsChatMessages gs2)
  gateAssert ("chat_commands.viewnote: " ++ show (shown, saidNotes))
    ("Bob Builder: owes me a Hat" `elem` shown && null saidNotes)
  putStrLn ("CHAT_COMMANDS_GATE PASS listed=" ++ show (length listed) ++ " typed=" ++ show (length rows)
    ++ " said=0 capitals=0 blanks=0 unfinished=answered unknown=said-as-typed offerfriend=one-person viewnote=shown-to-me-only")

-- [CHAT-LINKS] A click on a link opens the link that was drawn under the mouse: in nearby chat, in the open
-- conversation, in one that has its own window, and in a group.  Two links never share a button number.  Every part
-- runs before the gate stops, so one run shows all that is wrong.
chatLinksSuite :: IO ()
chatLinksSuite = do
  inventory <- newInventoryState
  openedRef <- newIORef ([] :: [String])
  let -- Two kinds of link whose click ends in an action a test can watch: a person's and a place's.
      actions = ViewerActions
        { vaRequestProfile = \who -> modifyIORef' openedRef (("person " ++ uuidToString who) :)
        , vaSearchMapName = \region -> modifyIORef' openedRef (("place " ++ region) :)
        }
      key :: Word8 -> BS.ByteString
      key = uuidBytes . testUuid
      person :: Word8 -> Text
      person n = "secondlife:///app/agent/" <> T.pack (uuidToString (testUuid n)) <> "/about"
      place :: Int -> Text
      place n = "secondlife://Gate" <> T.pack (show n) <> "/128/128/30"
      wanted :: Text -> [String]
      wanted link = case T.stripPrefix "secondlife:///app/agent/" link of
        Just rest -> ["person " ++ T.unpack (T.takeWhile (/= '/') rest)]
        Nothing   -> ["place " ++ T.unpack (T.takeWhile (/= '/') (T.drop (T.length "secondlife://") link))]
      byLetters :: Text -> Int
      byLetters = (`mod` 200) . abs . T.foldl' (\h c -> h * 31 + fromEnum c) 0
      -- The first place link from this one on that had the same number as the link.
      twinOf :: Int -> Text -> Text
      twinOf start link = place (until (\n -> byLetters (place n) == byLetters link) (+ 1) start)
      fresh = do
        gs <- newGUIStateWith (Map.union (Map.fromList [("Chat", True), ("IM", True), ("GroupChat", True)])
                                         PanelSpec.defaultPanelState)
        writeIORef (gsChatLogEnabled gs) False
        writeIORef (gsActiveIMTab gs) (Just (key 0xA0))
        pure gs
      says gs line = guiAddChat gs "Gate Nearby" (T.unpack line) 1
      writes gs who line = guiAddIMMessage gs (key who) (T.pack ("Gate " ++ show who)) line False
      -- The link buttons of a drawing: number, name, and the link the tooltip shows.
      linksOf :: [UICmd] -> [(Word32, Text, Text)]
      linksOf cmds = [ (bid, name, link) | (ColorButton bid name _ _ _, Tooltip tip) <- zip cmds (drop 1 cmds)
                                         , Just link <- [T.stripPrefix "Click to open: " tip] ]
      drawAll gs = linksOf <$> renderAllPanels gs (landmarksGateContext inventory)
      drawNearby gs = linksOf <$> renderChat gs
      click gs (bid, _, _) = do
        writeIORef openedRef []
        handleUIEvents gs actions "Gate" "Resident" [ButtonClicked bid]
        reverse <$> readIORef openedRef
      opensItsOwn gs button@(_, _, link) = (== wanted link) <$> click gs button
      -- (as many buttons as links were written, and each opens its own link)
      judge n drawn ok = (length drawn == n && and ok, show (length drawn) ++ " drawn, " ++ show (length (filter not ok)) ++ " open another link")
      parts :: [(String, IO (Bool, String))]
      parts =
        [ ("two-links-nearby-and-friend", do
            -- One is said nearby, one is written by a friend.
            gs <- fresh
            says gs ("look " <> twinOf 1 (person 0x61))
            writes gs 0xA0 ("this is " <> person 0x61)
            drawn <- drawAll gs
            judge 2 drawn <$> mapM (opensItsOwn gs) drawn)
        , ("270-links-in-four-windows", do
            gs <- fresh
            forM_ [1 .. 90] $ \n -> says gs ("see " <> place n)
            forM_ [101 .. 160] $ \n -> writes gs 0xA0 ("see " <> place n)
            forM_ [201 .. 260] $ \n -> writes gs 0xA8 ("see " <> place n)
            modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = True }) (key 0xA8))
            guiAddGroupChatSession gs (key 0xB0) "Gate Group"
            forM_ [301 .. 360] $ \n -> guiAddGroupIMMessage gs (key 0xB0) "Gate Member" ("see " <> place n) False
            writeIORef (gsGroupChatActiveTab gs) (Just (key 0xB0))
            drawn <- drawAll gs
            (same, got) <- judge 270 drawn <$> mapM (opensItsOwn gs) drawn
            let numbers = Set.size (Set.fromList [ bid | (bid, _, _) <- drawn ])
            pure (same && numbers == 270, got ++ ", " ++ show numbers ++ " numbers"))
        , ("line-between-drawing-and-click", do
            -- It arrives in a conversation that sorts in front of the open one, and nearby.
            gs <- fresh
            writes gs 0xA0 ("this is " <> person 0x62)
            drawn <- drawAll gs
            writes gs 0x10 ("no, this " <> twinOf 1000 (person 0x62))
            says gs ("or this " <> twinOf 2000 (person 0x62))
            judge 1 drawn <$> mapM (opensItsOwn gs) drawn)
        , ("same-link-again", do
            -- Three copies in one window, one in another: each is a button of its own, and each opens the link.
            gs <- fresh
            says gs ("first " <> place 7)
            says gs ("again " <> place 7 <> " and " <> place 7)
            writes gs 0xA0 ("here too " <> place 7)
            nearby <- drawNearby gs
            drawn <- drawAll gs
            (same, got) <- judge 4 drawn <$> mapM (opensItsOwn gs) drawn
            let names = Set.size (Set.fromList [ name | (_, name, _) <- nearby ])
                texts = Set.size (Set.fromList [ fst (T.breakOn "##" name) | (_, name, _) <- nearby ])
            pure (same && (length nearby, names, texts) == (3, 3, 1)
                 , got ++ ", nearby " ++ show (length nearby) ++ " copies with " ++ show names ++ " names"))
        , ("same-link-again-in-every-window", do
            -- Each window by itself, with the same three lines: as many buttons, a name for each, and each opens its link.
            -- Places only: nearby chat and the chat bar show a person's link as the name, not as a button.
            let three = ["first " <> place 7, "then " <> place 8, "again " <> place 7]
                talk poppedOut gs = do
                  forM_ three (writes gs 0xA0)
                  modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = poppedOut }) (key 0xA0))
                club gs = do
                  guiAddGroupChatSession gs (key 0xB0) "Gate Group"
                  forM_ three $ \line -> guiAddGroupIMMessage gs (key 0xB0) "Gate Member" line False
                  writeIORef (gsGroupChatActiveTab gs) (Just (key 0xB0))
                windows =
                  [ ("Chat", ["Chat"], \gs -> mapM_ (says gs) three)
                  , ("bar", [], \gs -> writeIORef (gsChatOverlay gs) True >> mapM_ (says gs) three)
                  , ("IM", ["IM"], talk False)
                  , ("popped-out", ["IM"], talk True)
                  , ("GroupChat", ["GroupChat"], club) ]
            results <- forM windows $ \(window, open, fill) -> do
              gs <- fresh
              writeIORef (gsChatOverlay gs) False
              writeIORef (gsPanelOpen gs) $
                Map.union (Map.fromList [ (panel, panel `elem` open) | panel <- ["Chat", "IM", "GroupChat"] ]) PanelSpec.defaultPanelState
              () <- fill gs
              drawn <- drawAll gs
              (own, got) <- judge 3 drawn <$> mapM (opensItsOwn gs) drawn
              let names = Set.size (Set.fromList [ name | (_, name, _) <- drawn ])
              pure (own && names == 3, window ++ ": " ++ got ++ ", " ++ show names ++ " names")
            pure (all fst results, intercalate "; " [ got | (False, got) <- results ]))
        , ("person-link-in-messages-and-group-chat", do
            -- There a person's link is a button (nearby chat shows the name): one in each window, and it opens that person.
            let who = "this is " <> person 0x64
                talk poppedOut gs = do
                  writes gs 0xA0 who
                  modifyIORef' (gsIMSessions gs) (Map.adjust (\s -> s { isWindowOpen = poppedOut }) (key 0xA0))
                club gs = do
                  guiAddGroupChatSession gs (key 0xB0) "Gate Group"
                  guiAddGroupIMMessage gs (key 0xB0) "Gate Member" who False
                  writeIORef (gsGroupChatActiveTab gs) (Just (key 0xB0))
                windows =
                  [ ("IM", ["IM"], talk False)
                  , ("popped-out", ["IM"], talk True)
                  , ("GroupChat", ["GroupChat"], club) ]
            results <- forM windows $ \(window, open, fill) -> do
              gs <- fresh
              writeIORef (gsPanelOpen gs) $
                Map.union (Map.fromList [ (panel, panel `elem` open) | panel <- ["Chat", "IM", "GroupChat"] ]) PanelSpec.defaultPanelState
              () <- fill gs
              drawn <- drawAll gs
              (own, got) <- judge 1 drawn <$> mapM (opensItsOwn gs) drawn
              pure (own, window ++ ": " ++ got)
            pure (all fst results, intercalate "; " [ got | (False, got) <- results ]))
        , ("mouse-down-and-up", do
            -- They come from two drawings; lines arrive in between and old ones leave the window.
            gs <- fresh
            forM_ [1 .. 60] $ \n -> says gs ("see " <> place n)
            says gs ("mine " <> place 500)
            let mine = filter (\(_, _, link) -> link == place 500)
            down <- mine <$> drawNearby gs
            forM_ [61 .. 140] $ \n -> says gs ("see " <> place n)
            up <- mine <$> drawNearby gs
            pure (length down == 1 && down == up, show (down, up)))
        , ("51000-other-links", do
            -- A number from before never opens another link, and the link opens when it is drawn again.
            gs <- fresh
            says gs ("mine " <> place 500)
            before <- drawNearby gs
            others <- fmap sum $ forM [0 .. 5] $ \r -> do
              forM_ [0 .. 99] $ \row ->
                says gs (T.unwords [ place (1000 + (r * 100 + row) * 85 + k) | k <- [0 .. 84] ])
              length <$> drawNearby gs
            late <- concat <$> mapM (click gs) before
            says gs ("mine " <> place 500)
            again <- filter (\(_, _, link) -> link == place 500) <$> drawNearby gs
            (same, got) <- judge 1 again <$> mapM (opensItsOwn gs) again
            pure (same && length before == 1 && others == 51000 && late `elem` [[], wanted (place 500)]
                 , got ++ ", " ++ show others ++ " others, the old number opens " ++ show late))
        ]
  wrong <- fmap concat $ forM parts $ \(name, part) -> do
    (ok, got) <- part
    putStrLn ("CHAT_LINKS_GATE part=" ++ name ++ (if ok then " ok" else " WRONG: " ++ take 300 got))
    pure [ name | not ok ]
  gateAssert ("chat_links.wrong: " ++ intercalate " " wrong) (null wrong)
  putStrLn ("CHAT_LINKS_GATE PASS parts=" ++ show (length parts))

-- [LINE-START] Where a typed line goes.  The expected values are those of Linden's viewer (indra/newview/llfloaterimnearbychat.cpp,
-- commit 6ecec638, 2026-12-17; read by lane-HUNTH): 916-921 "//", 924-953 the number and the blanks after it, 957-960 what is no
-- channel, 647-674 and 804-808 a channel behind "/shout" and "/whisper".  Not Linden's, our choice: a channel without words, and
-- "//text" before any channel was used, are answered here and stay in the box.
-- Every line is typed into the chat bar's box (1002): the engine hands it over and empties the box, and what stands in the box
-- afterwards is read back.  The stand-in for the engine gives out the text of slot 1001 as the line typed last.
lineStartSuite :: IO ()
lineStartSuite = do
  inventory <- newInventoryState
  saidRef <- newIORef ([] :: [(Int, Int, String)])
  wentRef <- newIORef ([] :: [(Word64, Float, Float, Float)])
  let dore = (gridToRegionHandle 1001 1000, 1, 2, 3)
      -- A channel below 0 goes as the answer to a script's box, from ourselves: written here with -1 for how loud.
      actions = ViewerActions
        { vaSendChat = \loud channel line -> modifyIORef' saidRef (++ [(loud, channel, line)])
        , vaScriptDialogReply = \who channel place line ->
            modifyIORef' saidRef (++ [(if who == testUuid 0x01 && place == 0 then -1 else -2, channel, line)])
        , vaTeleportToRegion = \handle x y z -> modifyIORef' wentRef (++ [(handle, x, y, z)]) }
      newViewer = do
        gs <- newGUIStateWith (Map.insert "Chat" False PanelSpec.defaultPanelState)
        writeIORef (gsChatLogEnabled gs) False
        writeIORef (gsOurAgentId gs) (uuidToString (testUuid 0x01))
        writeIORef (wmsRegions (gsWorldMap gs)) (Map.singleton (1001, 1000) (MapRegionInfo 1001 1000 "Dore" 0 0 0))
        pure gs
      answersOf gs = do
        rows <- toList <$> readIORef (gsChatMessages gs)
        pure [ T.unpack (cmMessage row) | row <- rows, cmFrom row == "[Chat]" ]
      -- What one line did: said, teleported to, answered in Chat, left in the box.
      enter gs line = do
        writeIORef saidRef []
        writeIORef wentRef []
        setInputBuf 1001 line
        setInputBuf 1002 ""
        before <- length <$> answersOf gs
        handleUIEvents gs actions "Gate" "Resident" [TextChanged 1002]
        said <- readIORef saidRef
        went <- readIORef wentRef
        answers <- drop before <$> answersOf gs
        box <- getInputBuf 1002
        pure (said, went, answers, box)
      goesOut =   -- typed before, typed now, what goes out
        [ ([], "/1text", (1, 1, "text"))
        , ([], "/1 text", (1, 1, "text"))
        , ([], "/1   text", (1, 1, "text"))
        , ([], "/1\ttext", (1, 1, "text"))
        , ([], "/-5 text", (-1, -5, "text"))
        , ([], "/-5text", (-1, -5, "text"))
        , ([], "/-5  text", (-1, -5, "text"))
        , ([], "/0 text", (1, 0, "text"))
        , ([], "/ 1 text", (1, 0, "/ 1 text"))
        , ([], "/--5 text", (1, 0, "/--5 text"))
        , ([], "text /1 text", (1, 0, "text /1 text"))
        , ([], "/shout /1 text", (2, 1, "text"))
        , ([], "/s /1text", (2, 1, "text"))
        , ([], "/whisper /1 text", (3, 1, "text"))
        , ([], "/w /1  text", (3, 1, "text"))
        , ([], "/SHOUT /1 Text", (2, 1, "Text"))
        , ([], "/shout text /1", (2, 0, "text /1"))
        , (["/7 x"], "//text", (1, 7, "text"))
        , (["/7 x"], "// text", (1, 7, " text"))
        , (["/7 x"], "//Text Two", (1, 7, "Text Two"))
        , (["/7 x"], "/shout //text", (2, 7, "text"))
        , (["/7 x", "hello", "//y"], "//text", (1, 7, "text"))
        , (["/7 x", "/shout /8 y"], "//text", (1, 8, "text"))
        , (["/7 x", "/-5 y"], "//text", (-1, -5, "text"))
        , (["/7 x", "/0 y"], "//text", (1, 0, "text"))
        , (["/7 x"], "/ 1 text", (1, 0, "/ 1 text"))
        ] :: [([String], String, (Int, Int, String))]
      stays =     -- typed before, typed now, how the answer begins
        [ ([], "//text", "// sends to the channel used last")
        , ([], "/shout //text", "// sends to the channel used last")
        , ([], "/1", "/1 is a channel without any words")
        , ([], "/-5 ", "/-5 is a channel without any words")
        , ([], "/shout /1", "/shout /1 is a channel without any words")
        , (["/7 x"], "//", "// is a channel without any words")
        , ([], "/anim", "/anim needs something after it")
        , ([], "/ANIM ", "/anim needs something after it")
        , ([], "/layout save", "/layout save needs something after it")
        ] :: [([String], String, String)]
      hint = "To go there: click the link, or type /tp and the link."
      links = [ "http://maps.secondlife.com/secondlife/Dore/1/2/3", "https://maps.secondlife.com/secondlife/Dore/1/2/3"
              , "http://slurl.com/secondlife/Dore/1/2/3", "secondlife://Dore/1/2/3", "secondlife:///app/teleport/Dore/1/2/3" ] :: [String]
      wrongIf what got want = [ what ++ " -> " ++ show got | got /= want ]
  out <- fmap concat $ forM goesOut $ \(before, line, want) -> do
    gs <- newViewer
    mapM_ (enter gs) before
    got <- enter gs line
    pure (wrongIf (show (before, line)) got ([want], [], [], ""))
  kept <- fmap concat $ forM stays $ \(before, line, start) -> do
    gs <- newViewer
    mapM_ (enter gs) before
    (said, went, answers, box) <- enter gs line
    pure (wrongIf (show (before, line)) (said, went, map (start `isPrefixOf`) answers, box) ([], [], [True], line))
  -- A refused line that is finished then goes out and leaves the box.
  finished <- do
    gs <- newViewer
    _ <- enter gs "/1"
    wrongIf "\"/1\", then \"/1 text\"" <$> enter gs "/1 text" <*> pure ([(1, 1, "text")], [], [], "")
  -- Place links: said, never a teleport by themselves; "/tp <link>" goes there and says nothing.
  places <- fmap concat $ forM links $ \link -> do
    gs <- newViewer
    let whole = link ++ " come and see"
    more <- enter gs whole
    alone <- enter gs link
    shouted <- enter gs ("/shout " ++ link)
    tp <- enter gs ("/tp " ++ link)
    pure (wrongIf (show whole) more ([(1, 0, whole)], [], [], "") ++ wrongIf (show link) alone ([(1, 0, link)], [], [hint], "")
          ++ wrongIf ("/shout " ++ show link) shouted ([(2, 0, link)], [], [hint], "") ++ wrongIf ("/tp " ++ show link) tp ([], [dore], [], ""))
  webPage <- do
    gs <- newViewer
    wrongIf "a web page" <$> enter gs "https://example.com/page" <*> pure ([(1, 0, "https://example.com/page")], [], [], "")
  -- The link is a button in our own line and in somebody else's, in the Chat window and in the chat bar, and a click goes there.
  clicks <- fmap concat $ forM [ (link, ours, inWindow) | link <- links, ours <- [True, False], inWindow <- [True, False] ] $ \(link, ours, inWindow) -> do
    gs <- newViewer
    writeIORef (gsPanelOpen gs) (Map.insert "Chat" inWindow PanelSpec.defaultPanelState)
    writeIORef (gsChatOverlay gs) (not inWindow)
    if ours then () <$ enter gs link else guiAddChat gs "Bob Gate" ("come to " ++ link ++ " now") 1
    cmds <- renderAllPanels gs (landmarksGateContext inventory)
    let buttons = [ i | (ColorButton i _ _ _ _, Tooltip tip) <- zip cmds (drop 1 cmds), tip == "Click to open: " <> T.pack link ]
    writeIORef wentRef []
    handleUIEvents gs actions "Gate" "Resident" (map ButtonClicked buttons)
    went <- readIORef wentRef
    pure (wrongIf ("a click on " ++ show link ++ (if ours then ", our line" else ", Bob's line") ++ (if inWindow then ", Chat window" else ", chat bar"))
                  (length buttons, went) (1, [dore]))
  -- A link to a person is no button in either of them, it is the name (relay objects write one in every line).
  names <- fmap concat $ forM [True, False] $ \inWindow -> do
    gs <- newViewer
    writeIORef (gsPanelOpen gs) (Map.insert "Chat" inWindow PanelSpec.defaultPanelState)
    writeIORef (gsChatOverlay gs) (not inWindow)
    writeIORef (gsNameCache gs) (Map.singleton (uuidToString (testUuid 0x40)) "Anna Lee")
    guiAddChat gs "Gate Relay" ("secondlife:///app/agent/" ++ uuidToString (testUuid 0x40) ++ "/about: hello") 1
    cmds <- renderAllPanels gs (landmarksGateContext inventory)
    let drawn = T.pack (show cmds)
    pure (wrongIf ("a link to a person" ++ (if inWindow then ", Chat window" else ", chat bar"))
                  ("app/agent" `T.isInfixOf` drawn, "Anna Lee: hello" `T.isInfixOf` drawn) (False, True))
  let wrong = out ++ kept ++ finished ++ places ++ webPage ++ clicks ++ names
      asked = length goesOut + length stays + 1 + 4 * length links + 1 + 4 * length links + 2
  gateAssert ("line_start.rows: " ++ show (length wrong) ++ " of " ++ show asked ++ " wrong: " ++ intercalate " ; " wrong) (null wrong)
  putStrLn ("LINE_START_GATE PASS rows=" ++ show asked ++ " channel=as-Linden last-channel=kept refused=stays-in-the-box place-link=said,button,/tp-only person-link=name")

-- [RIGHTS] What friends may do: see us online (1), see us on the map (2), change our objects (4).  /mapright and /editright
-- switched 1 and 2, so "/editright" let a friend see where we are; the letters beside a name were one bit off too; and a change
-- while we were logged in stood on the wrong side of them, or nowhere.  Every number here is written out, not computed.
friendRightsSuite :: IO ()
friendRightsSuite = do
  let us = testUuid 0x01
      session = testUuid 0x08
      alice = testUuid 0x10
      alan = testUuid 0x20
      stranger = testUuid 0x40
      -- Every combination, the letters for it, and what /mapright and /editright make of it.
      combos = [ (0, "..", 2, 4), (1, "..", 3, 5), (2, "M.", 0, 6), (3, "M.", 1, 7)
               , (4, ".E", 6, 0), (5, ".E", 7, 1), (6, "ME", 4, 2), (7, "ME", 5, 3) ] :: [(Int, String, Int, Int)]
      block who rights = rawUuid who ++ [fromIntegral rights, 0, 0, 0] :: [Word8]
      -- GrantUserRights = Low 320, as we send it; ChangeUserRights = Low 321, as the region sends it.
      granted who rights = BS.pack $ concat
        [ [0x40], [0], [0xFF, 0xFF, 0x01, 0x40], rawUuid us, rawUuid session, [1], block who rights ]
      changed giver blocks = BS.pack $ concat
        [ [0], [0, 0, 0, 9], [0], [0xFF, 0xFF, 0x01, 0x41], rawUuid giver, [fromIntegral (length blocks)], concat blocks ]
  outRef <- newIORef (0 :: Int)
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.getSocketName receiver >>= Socket.connect sock
      cfg <- newUdpConfig sock us session 0 terrain
      let actions = ViewerActions
            { vaGrantFriendRights = \who rights -> modifyIORef' outRef (+ 1) >> sendGrantUserRights cfg who rights }
          -- Alice stands before Alan, and she lets us see her on the map.
          newViewer names given has = do
            gs <- newGUIStateWith (Map.insert "Chat" False PanelSpec.defaultPanelState)
            writeIORef (gsChatLogEnabled gs) False
            writeIORef (gsOurAgentId gs) (uuidToString us)
            writeIORef (gsFriends gs) (Map.fromList
              [ (uuidToString who, FriendInfo { fiName = name, fiOnline = True, fiRightsGiven = g, fiRightsHas = h })
              | (who, name, g, h) <- zipWith (\who (name, (g, h)) -> (who, name, g, h)) [alice, alan] (zip names [(1, 2), (given, has)]) ])
            writeIORef (ucOnGrantRights cfg) (wireFriendRightsUpdate gs (const (pure ())) us)
            pure gs
          -- (given, has) of Alice and of Alan.
          rightsNow gs = do
            friends <- readIORef (gsFriends gs)
            pure [ (fiRightsGiven f, fiRightsHas f) | who <- [alice, alan], Just f <- [Map.lookup (uuidToString who) friends] ]
          -- One typed line: the packets it sent, everybody's rights after it, what Chat says, what is left in the box.
          enter gs line = do
            writeIORef outRef 0
            before <- length <$> readIORef (gsChatMessages gs)
            setInputBuf 1001 line
            setInputBuf 1002 ""
            ended <- try (handleUIEvents gs actions "Gate" "Own" [TextChanged 1002]) :: IO (Either SomeException ())
            calls <- readIORef outRef
            packets <- replicateM calls (timeout 2000000 (SocketBS.recv receiver 2048))
            rights <- rightsNow gs
            said <- map (T.unpack . cmMessage) . drop before . toList <$> readIORef (gsChatMessages gs)
            box <- getInputBuf 1002
            pure ( [ BS.take 1 p <> BS.drop 5 p | Just p <- packets ], rights, said ++ [ "STOPPED: " ++ show e | Left e <- [ended] ], box )
          gate = ["Gate Alice", "Gate Alan"]
      -- 1. Each command changes its own right and no other, for this friend and nobody else, and says so.
      switched <- forM [ (given, line, want, answer)
                       | (given, _, viaMap, viaEdit) <- combos
                       , (line, want, answer) <-
                           [ ("/mapright Gate Alan", viaMap, if given `elem` [2, 3, 6, 7]
                               then "Gate Alan can no longer see you on the map."
                               else "Gate Alan can now see you on the map. To take this back, type /mapright Gate Alan again.")
                           , ("/editright Gate Alan", viaEdit, if given >= 4
                               then "Gate Alan can no longer change your objects."
                               else "Gate Alan can now change, delete or take ANY of your objects in the world. To take this back, type /editright Gate Alan again.")
                           ] ] $ \(given, line, want, answer) -> do
        gs <- newViewer gate given 5
        (sent, rights, said, box) <- enter gs line
        pure ( [ show given ++ " " ++ line ++ " -> " ++ show rights | sent /= [granted alan want] || rights /= [(1, 2), (want, 5)] ]
             , [ show given ++ " " ++ line ++ " says " ++ show (said, box) | said /= [answer] || box /= "" ] )
      -- 2. Nothing short of the full name.
      refused <- forM
        [ (gate, "/editright alan", "/editright needs the full name: /editright Gate Alan."), (gate, "/mapright alan", "/mapright needs the full name: /mapright Gate Alan.")
        , (gate, "/editright al", "fits 2 friends"), (gate, "/editright gate al", "fits 2 friends"), (gate, "/editright Gate Alan Smith", "none of your friends")
        , (gate, "/editright Alan Gate", "none of your friends"), (gate, "/editright", "/editright full name")
        , (["Gate Twin", "Gate Twin"], "/editright Gate Twin", "2 of your friends are called 'Gate Twin'") ] $ \(names, line, words') -> do
        gs <- newViewer names 1 0
        got@(sent, rights, said, box) <- enter gs line
        pure [ line ++ " -> " ++ show got | not (null sent && rights == [(1, 2), (1, 0)] && box == line && map (words' `isInfixOf`) said == [True]) ]
      accepted <- forM [ (gate, "/EDITRIGHT  gate  ALAN "), (["Gate Alice", "Alan"], "/editright Alan Resident"), (["Alan Gate", "Alan"], "/editright alan") ] $ \(names, line) -> do
        gs <- newViewer names 1 0
        got@(sent, rights, _, box) <- enter gs line
        pure [ line ++ " -> " ++ show got | sent /= [granted alan 5] || rights /= [(1, 2), (5, 0)] || box /= "" ]
      -- 3. The letters: what they let us do / what we let them do.  The text over them says which side is whose.
      drawn <- forM [ (given, has, h ++ "/" ++ g) | (given, g, _, _) <- combos, (has, h, _, _) <- combos ] $ \(given, has, want) -> do
        gs <- newViewer gate given has
        cmds <- renderFriends gs
        let rows = [ (T.unpack t, [ hint | Tooltip hint <- [next] ]) | (ColorTextAtomic t _ _ _, next) <- zip cmds (drop 1 cmds), T.length t == 5, T.index t 2 == '/' ]
            explains hint = BS.length (TE.encodeUtf8 hint) <= 127 && all (`T.isInfixOf` hint)
              [ "M = may see on the map", "E = may edit objects", "Left: they let you", "right: you let them", "/mapright", "/editright" ]
        pure ( [ show (given, has) ++ " -> " ++ show (map fst rows) | map fst rows /= ["M./..", want] ]
             , [ "over " ++ letters ++ ": " ++ show hints | (letters, hints) <- rows, map explains hints /= [True] ] )
      -- 4. A change that comes in: ours comes back with us first, a friend's names the friend first.
      heard <- forM
        [ ("ours", changed us [block alan 3], [(1, 2), (3, 1)]), ("a friend's", changed alan [block us 6], [(1, 2), (1, 6)])
        , ("ours for two", changed us [block alan 3, block alice 5], [(5, 2), (3, 1)]), ("a stranger's", changed stranger [block us 4], [(1, 2), (1, 1)])
        , ("ours for a stranger", changed us [block stranger 4], [(1, 2), (1, 1)])
        , ("cut short", BS.take 40 (changed alan [block us 6]), [(1, 2), (1, 1)]) ] $ \(name, packet, want) -> do
        gs <- newViewer gate 1 1
        handlePacket cfg packet
        rights <- rightsNow gs
        pure [ name ++ " -> " ++ show rights | rights /= want ]
      let groups = [ ("own-right-only", concatMap fst switched), ("says-so", concatMap snd switched), ("full-name-only", concat (refused ++ accepted))
                   , ("letters", concatMap fst drawn), ("hover", take 1 (concatMap snd drawn)), ("incoming", concat heard) ] :: [(String, [String])]
      gateAssert ("friend_rights.rows: wrong " ++ unwords [ name ++ "=" ++ show (length wrong) | (name, wrong) <- groups ]
                  ++ " ; the first of each: " ++ intercalate " ; " (concatMap (take 3 . snd) groups)) (all (null . snd) groups)
      putStrLn ("FRIEND_RIGHTS_GATE PASS switched=" ++ show (length switched) ++ " part-of-a-name=" ++ show (length refused) ++ "(nothing sent) letters="
        ++ show (length drawn) ++ " incoming=" ++ show (length heard) ++ " wire=Low320/Low321")

-- [NAMES] A command that takes a name acts for the ONE person (or group) the name means, or for nobody (Envy, 12-23: "no command
-- may ever fall back to the first person nearby").  Most of them took the first of several, and a name that is not there is part
-- of every name.  Alice stands before Alan in every list here, so whoever takes the first one takes the wrong one.
-- Each line is typed into the chat bar's box, as in lineStartSuite.  What counts: what went out, what changed in the viewer, what
-- stands in Chat, and what is left in the box.
commandNamesSuite :: IO ()
commandNamesSuite = do
  outRef <- newIORef ([] :: [String])
  let known = [ (0x01, "ourselves"), (0x10, "Alice"), (0x20, "Alan"), (0x50, "Bob"), (0x60, "Carl"), (0x68, "Carl-2"), (0x80, "Dana")
              , (0x90, "Erin"), (0xA0, "Ann"), (0xB0, "Annabel"), (0x30, "Group"), (0x38, "Garden") ] :: [(Word8, String)]
      idOf n = uuidToString (testUuid n)
      who ident = head ([ name | (n, name) <- known, idOf n == ident ] ++ [ident])
      whoU = who . uuidToString
      out what = modifyIORef' outRef (++ [what])
      actions = ViewerActions
        { vaSendChat = \_ _ line -> out ("SAID " ++ line)
        , vaSendIM = \to _ _ line _ -> out ("im " ++ whoU to ++ ": " ++ line)
        , vaFocusCamera = \(x, _, _) -> out ("look at x=" ++ show x)
        , vaCopyToClipboard = \line -> True <$ out ("copy " ++ who line)
        , vaRequestProfile = \u -> out ("profile " ++ whoU u)
        , vaOfferTeleport = \u _ -> out ("tpoffer " ++ whoU u)
        , vaOfferFriendship = \u _ -> out ("offerfriend " ++ whoU u)
        , vaEjectUser = \u -> out ("eject " ++ whoU u)
        , vaEstBan = \u -> out ("estban " ++ whoU u)
        , vaFreezeUser = \u on -> out ("freeze " ++ whoU u ++ " " ++ show on)
        , vaGrantFriendRights = \u rights -> out ("rights " ++ whoU u ++ " " ++ show rights)
        , vaInviteToGroup = \g u _ -> out ("invite " ++ whoU u ++ " " ++ whoU g)
        , vaLeaveGroup = \g -> out ("leave " ++ whoU g)
        , vaGroundSit = out "ground sit"
        , vaSendAgentSit = out "the end of a sit on an object" }
      newViewer = do
        gs <- newGUIStateWith (Map.insert "Chat" False PanelSpec.defaultPanelState)
        writeIORef (gsChatLogEnabled gs) False
        writeIORef (gsOurAgentId gs) (idOf 0x01)
        writeIORef (gsNearbyYouIdx gs) 0
        -- Erin's name has not come yet: she is listed under her id, 90919293-...
        writeIORef (gsNearby gs)
          [ NearbyAvatar { naUUID = T.pack (idOf n), naName = T.pack name, naX = x, naY = 0, naZ = 0 }
          | (n, name, x) <- [ (0x01, "Gate Own", 0), (0x10, "Gate Alice", 10), (0x20, "Gate Alan", 20), (0x50, "Bob Tester", 30)
                            , (0x60, "Carl Twin", 40), (0x68, "Carl Twin", 50), (0x80, "Dana", 60), (0x90, idOf 0x90, 70) ] ]
        -- Bob is one person with two spellings.  All three may see us online (1).
        writeIORef (gsFriends gs) (Map.fromList
          [ (idOf n, FriendInfo { fiName = name, fiOnline = True, fiRightsGiven = 1, fiRightsHas = 0 })
          | (n, name) <- [ (0x10, "Gate Alice"), (0x20, "Gate Alan"), (0x50, "Bobby Tester") ] ])
        writeIORef (gsGroups gs)
          [ GroupInfo { giGroupId = idOf n, giName = name, giTitle = "" } | (n, name) <- [ (0x38, "Gate Garden"), (0x30, "Gate Group") ] ]
        writeIORef (gsMuted gs) Set.empty       -- a new state reads what the line before it saved
        writeIORef (gsWatchlist gs) Set.empty
        writeIORef (gsFriendNotes gs) (Map.fromList [ (idOf n, "met at Dore") | n <- [0x10, 0x20] ])
        pure gs
      facts gs = do
        muted <- Set.toList <$> readIORef (gsMuted gs)
        watched <- Set.toList <$> readIORef (gsWatchlist gs)
        notes <- Map.toList <$> readIORef (gsFriendNotes gs)
        friends <- Map.toList <$> readIORef (gsFriends gs)
        chats <- Map.keys <$> readIORef (gsIMSessions gs)
        groups <- readIORef (gsGroups gs)
        paying <- readIORef (gsPayDialog gs)
        pure ([ "muted " ++ who i | i <- muted ] ++ [ "watched " ++ who i | i <- watched ] ++ [ "note " ++ who i ++ ": " ++ T.unpack n | (i, n) <- notes ]
              ++ [ "has rights " ++ who i ++ " " ++ show (fiRightsGiven f) | (i, f) <- friends ] ++ [ "chat " ++ whoU (LLUUID key) | key <- chats ]
              ++ [ "group " ++ giName g | g <- groups ] ++ [ "pay " ++ whoU (pdTargetUUID d) ++ " " ++ show (pdPrefill d) | Just d <- [paying] ])
      -- Our lines in Chat: the answers ("[Chat]"), and what a command shows.  A row without a sender belongs to the one above.
      linesOf gs = do
        rows <- toList <$> readIORef (gsChatMessages gs)
        pure [ (T.unpack (cmFrom row), T.unpack (cmMessage row)) | row <- rows, not (T.null (cmFrom row)) ]
      -- What one line did, the answers it got, and what is left in the box.
      enter gs line = do
        writeIORef outRef []
        old <- facts gs
        shown <- length <$> linesOf gs
        setInputBuf 1001 line
        setInputBuf 1002 ""
        ended <- try (handleUIEvents gs actions "Gate" "Own" [TextChanged 1002]) :: IO (Either SomeException ())
        went <- readIORef outRef
        new <- facts gs
        added <- drop shown <$> linesOf gs
        box <- getInputBuf 1002
        pure ( went ++ [ '+' : fact | fact <- new, fact `notElem` old ] ++ [ '-' : fact | fact <- old, fact `notElem` new ]
                 ++ [ from ++ " " ++ text | (from, text) <- added, from /= "[Chat]" ] ++ [ "STOPPED: " ++ show e | Left e <- [ended] ]
             , [ text | ("[Chat]", text) <- added ], box )
      -- Typed before it, the command, what follows the name, and what it does for Alan.
      people =
        [ ("", "/look", "", ["look at x=20.0"])
        , ("", "/distance", "", ["[Distance] Gate Alan: 20m"])
        , ("", "/uuid", "", ["copy Alan", "[UUID] Gate Alan: " ++ idOf 0x20 ++ " (copied)"])
        , ("", "/avatar", "", ["[Avatar] Gate Alan (Friend)"])
        , ("", "/profile", "", ["profile Alan"])
        , ("", "/viewnote", "", ["[Notes] Gate Alan: met at Dore"])
        , ("", "/tpoffer", "", ["tpoffer Alan"])
        , ("", "/tphere", "", ["tpoffer Alan"])
        , ("", "/offerfriend", "", ["offerfriend Alan"])
        , ("", "/eject", "", ["eject Alan"])
        , ("", "/estban", "", ["estban Alan"])
        , ("", "/freeze", "", ["freeze Alan True"])
        , ("", "/unfreeze", "", ["freeze Alan False"])
        , ("", "/mute", "", ["+muted Alan"])
        , ("", "/block", "", ["+muted Alan"])
        , ("", "/ignore", "", ["+muted Alan"])
        , ("both", "/unmute", "", ["-muted Alan"])
        , ("both", "/unblock", "", ["-muted Alan"])
        , ("", "/watch", "", ["+watched Alan", "[Watch] Added Gate Alan to watchlist"])
        , ("both", "/unwatch", "", ["-watched Alan", "[Watch] Removed Gate Alan from watchlist"])
        , ("", "/mapright", "", ["rights Alan 3", "+has rights Alan 3", "-has rights Alan 1"
                              , "[Friends] Gate Alan can now see you on the map. To take this back, type /mapright Gate Alan again."])
        , ("", "/editright", "", ["rights Alan 5", "+has rights Alan 5", "-has rights Alan 1"
                               , "[Friends] Gate Alan can now change, delete or take ANY of your objects in the world. To take this back, type /editright Gate Alan again."])
        , ("", "/im", "", ["+chat Alan"])
        , ("", "/im", " hello there", ["im Alan: hello there", "+chat Alan"])
        , ("", "/note", " owes me a hat", ["+note Alan: owes me a hat", "-note Alan: met at Dore"])
        , ("", "/invite", " gate group", ["invite Alan Group"])
        , ("", "/pay", " 5", ["+pay Alan Just \"5\""])
        ] :: [(String, String, String, [String])]
      own = ["/uuid", "/im", "/pay"] :: [String]   -- alone: our own id, the messages, the thing we picked
      groupRows =
        [ ("", "/leave", "", ["leave Group", "-group Gate Group"])
        , ("", "/groupim", "", ["im Group: ", "+chat Group"]) ] :: [(String, String, String, [String])]
      prepared before = do
        gs <- newViewer
        when (before == "both") $ do
          writeIORef (gsMuted gs) (Set.fromList (map idOf [0x10, 0x20]))
          writeIORef (gsWatchlist gs) (Set.fromList (map idOf [0x10, 0x20]))
        pure gs
      -- Nothing done, one answer with all these words in it, and the line still in the box.
      refused gs line wordsOf = do
        (did, answers, box) <- enter gs line
        pure [ show line ++ " -> " ++ show (did, answers, box)
             | not (null did && box == line && length answers == 1 && all (`isInfixOf` concat answers) wordsOf) ]
      acts gs line want = do
        got <- enter gs line
        pure [ show line ++ " -> " ++ show got | got /= (want, [], "") ]
      tableRow short several one (before, command, rest, want) = do
        -- Every command alone shows how it is typed, but for the three that mean something then.
        alone <- fmap concat $ forM [ command ++ blank | blank <- ["", " "], command `notElem` own ] $ \line -> do
          gs <- prepared before
          refused gs line [command ++ " needs something after it: " ++ command ++ " "]
        many <- prepared before >>= \gs -> refused gs (command ++ " " ++ short ++ rest) [command, "fits", several]
        exact <- prepared before >>= \gs -> acts gs (command ++ " " ++ one ++ rest) want
        pure (alone ++ many ++ exact)
      fresh check = newViewer >>= check :: IO [String]
      newFriends gs = writeIORef (gsFriends gs) (Map.fromList
        [ (idOf n, FriendInfo { fiName = name, fiOnline = True, fiRightsGiven = 1, fiRightsHas = 1 }) | (n, name) <- [ (0xA0, "Ann Resident"), (0xB0, "Annabel Lee") ] ])
      single =
        [ -- One person in two lists, under two spellings.
          fresh (\gs -> acts gs "/tpoffer bob" ["tpoffer Bob"])
        , fresh (\gs -> acts gs "/im bob" ["+chat Bob"])
        , fresh (\gs -> acts gs "/im Bobby Tester hi" ["im Bob: hi", "+chat Bob"])
          -- John Doe is not here, John Smith is: the text for the one does not go to the other.
        , fresh (\gs -> refused gs "/im Bob Doe hi" ["/im Bob Tester and your text"])
        , fresh (\gs -> refused gs "/note Bob Doe owes me" ["/note Bob Tester and your text"])
        , fresh (\gs -> refused gs "/im Zoe hi" ["is called 'Zoe'"])
        , fresh (\gs -> acts gs "/IM  gate  ALAN   Hello  You" ["im Alan: Hello  You", "+chat Alan"])
        , fresh (\gs -> acts gs "/im Dana Resident hi" ["im Dana: hi", "+chat Dana"])
        , fresh (\gs -> acts gs "/mute Dana Resident" ["+muted Dana"])
          -- "Bob Resident" is a full name: Bob, who has just left, and not Bob Tester, who stands here.  A group has no surname.
        , fresh (\gs -> refused gs "/estban Bob Resident" ["nobody nearby is called 'Bob Resident'"])
        , fresh (\gs -> refused gs "/pay Bob Resident 5" ["nobody nearby is called 'Bob Resident'"])
        , fresh (\gs -> refused gs "/editright Alan Resident" ["none of your friends is called 'Alan Resident'"])
        , fresh (\gs -> refused gs "/im Bob Resident" ["no friend is called 'Bob Resident'"])
        , fresh (\gs -> refused gs "/im Bob Resident hi" ["no friend is called 'Bob Resident'"])
        , fresh (\gs -> refused gs "/leave Group Resident" ["none of your groups is called 'Group Resident'"])
          -- A new friend is "Ann Resident" until the grid's answer comes, and Annabel Lee has her name in hers.
        , fresh (\gs -> newFriends gs >> acts gs "/im Ann hi" ["im Ann: hi", "+chat Ann"])
        , fresh (\gs -> newFriends gs >> acts gs "/im Ann Resident hi" ["im Ann: hi", "+chat Ann"])
        , fresh (\gs -> newFriends gs >> acts gs "/tpoffer ann resident" ["tpoffer Ann"])
        , fresh (\gs -> refused gs "/pay Bob Tester 0" ["/pay needs a name and an amount"])
          -- Ourselves, two people of one name, a person without a name yet.
        , fresh (\gs -> refused gs "/mute Gate Own" ["nobody nearby"])
        , fresh (\gs -> refused gs "/freeze Carl Twin" ["fits 2 people", "the same name"])
        , fresh (\gs -> refused gs "/eject 9192" ["nobody nearby"])
        , fresh (\gs -> refused gs "/mapright Dana" ["none of your friends"])
        , fresh (\gs -> refused gs "/unwatch Gate Alan" ["nobody on your watch list"])
          -- The group of an invitation.
        , fresh (\gs -> refused gs "/invite Gate Alan" ["name of a group after Gate Alan"])
        , fresh (\gs -> refused gs "/invite Gate Alan gate g" ["fits 2 groups"])
        , fresh (\gs -> acts gs "/invite alan gate group" ["invite Alan Group"])
          -- The same as the Sit button on the ground, not the message that ends a sit on an object.
        , fresh (\gs -> acts gs "/groundsit" ["ground sit"])
        , fresh (\gs -> acts gs "/gsit" ["ground sit"])
        , fresh (\gs -> writeIORef (gsSelfSeated gs) True >> refused gs "/groundsit" ["/groundsit: you are sitting already. Click Get up first."])
        , fresh (\gs -> writeIORef (gsSelfSeated gs) True >> refused gs "/gsit" ["/gsit: you are sitting already. Click Get up first."])
        ] :: [IO [String]]
  -- A start reads the watch list file and closes it: here it can be deleted right after, and the list is still known.
  -- (Forced to the end first: a file left open would also stop the clean-up of this suite, and that error hides ours.)
  writeFile "watchlist.txt" (idOf 0x20 ++ "\n")
  started <- newGUIStateWith (Map.insert "Chat" False PanelSpec.defaultPanelState)
  deleted <- try (removeFile "watchlist.txt") :: IO (Either SomeException ())
  listed <- Set.toList <$> readIORef (gsWatchlist started)
  let watchFile = either (const "still open") (const "closed") deleted ++ ", holds " ++ unwords (map who listed)
  _ <- evaluate (length watchFile)
  gateAssert ("command_names.watch-file: " ++ watchFile) (watchFile == "closed, holds Alan")
  table <- concat <$> mapM (tableRow "gate al" "Gate Alice, Gate Alan" "Gate Alan") people
  clubs <- concat <$> mapM (tableRow "gate g" "Gate Garden, Gate Group" "Gate Group") groupRows
  others <- concat <$> sequence single
  -- The letters beside a friend's name in the Friends window: M = the map, E = our objects.  They were one bit off, too.
  letters <- fmap concat $ forM [ (1, "../.."), (3, "../M."), (5, "../.E") ] $ \(rights, want) -> do
    gs <- newViewer
    modifyIORef' (gsFriends gs) (Map.map (\f -> f { fiRightsGiven = rights }) . Map.take 1)
    cmds <- renderFriends gs
    let drawn = [ T.unpack t | ColorTextAtomic t _ _ _ <- cmds, T.length t == 5, T.index t 2 == '/' ]
    pure [ "rights " ++ show rights ++ " -> " ++ show drawn | drawn /= [want] ]
  let wrong = table ++ clubs ++ others ++ letters
      asked = sum [ if command `elem` own then 2 else 4 | (_, command, _, _) <- people ++ groupRows ] + length single + 3
  gateAssert ("command_names.rows: " ++ show (length wrong) ++ " of " ++ show asked ++ " wrong: " ++ intercalate " ; " wrong) (null wrong)
  putStrLn ("COMMAND_NAMES_GATE PASS commands=" ++ show (length people + length groupRows) ++ " rows=" ++ show asked
    ++ " no-name=shows-how several=asks one=acts same-person-twice=one text-after-short-name=not-sent")

-- [RLV-STATUS] @getstatus names the rules of the object that asks, and only those; @getstatusall those of all objects. The first
-- six questions and answers are the examples of the public RLV API page, with a second object's rules held at the same time.
rlvStatusSuite :: IO ()
rlvStatusSuite = do
  st <- newRLVStateData
  wrongRef <- newIORef ([] :: [(String, Text, [Text])])
  let object n line = processRLVMessage st line (T.pack (uuidToString (testUuid n))) (T.pack ("object" ++ show n))
      cuffs = object 0x61
      cage  = object 0x62
      expect who asker rows = forM_ rows $ \(line, want) -> do
        said <- asker line
        unless (said == [want]) $ modifyIORef' wrongRef ((who, line, said) :)
  _ <- cuffs "@tploc=n,tplure=n,tplm=n,sittp=n"
  _ <- cage "@fly=n,tploc=n,detach:spine=n"
  expect "asking-object" cuffs
    [ ("@getstatus=2222",        "/tploc/tplure/tplm/sittp")
    , ("@getstatus:sittp=2222",  "/sittp")
    , ("@getstatus:tpl=2222",    "/tploc/tplure/tplm")
    , ("@getstatus:tpl;#=2222",  "#tploc#tplure#tplm")
    , ("@getstatus:;#=2222",     "#tploc#tplure#tplm#sittp")
    , ("@getstatus:;=2222",      "/tploc/tplure/tplm/sittp")
    , ("@getstatus:fly=2222",    "/") ]
  expect "other-object" cage
    [ ("@getstatus=2222",        "/fly/tploc/detach:spine")
    , ("@getstatus:detach=2222", "/detach:spine") ]
  expect "object-without-rules" (object 0x63) [("@getstatus=2222", "/"), ("@getstatus:;#=2222", "#")]
  expect "all-objects" (object 0x63)
    [ ("@getstatusall=2222",       "/tploc/tplure/tplm/sittp/fly/tploc/detach:spine")
    , ("@getstatusall:tpl;#=2222", "#tploc#tplure#tplm#tploc") ]
  -- The separator is said too: a sign or several are taken, a word, a number or a blank is not ("/" stands in its place).
  expect "separator" cuffs
    [ ("@getstatus:tpl;||=2222",         "||tploc||tplure||tplm")
    , ("@getstatus:zz;unlock=2222",      "/")
    , ("@getstatus:zz;/me kneels=2222",  "/")
    , ("@getstatus:zz;5=2222",           "/")
    , ("@getstatus:sittp;# #=2222",      "/sittp")   -- no comma here: it would end the command
    , ("@getstatusall:zz;unlock=2222",   "/") ]
  -- Asked for a second time a rule stays where it is; taken back and asked for again it goes to the end.
  _ <- cuffs "@tploc=n"
  _ <- cage "@fly=n"
  expect "second-time" cuffs [("@getstatus=2222", "/tploc/tplure/tplm/sittp")]
  expect "second-time-all" cage [("@getstatusall=2222", "/tploc/tplure/tplm/sittp/fly/tploc/detach:spine")]
  _ <- cuffs "@tploc=y,tploc=n"
  expect "taken-back" cuffs [("@getstatus=2222", "/tplure/tplm/sittp/tploc")]
  wrong <- reverse <$> readIORef wrongRef
  gateAssert ("rlv.status: " ++ show (length wrong) ++ " wrong: " ++ show wrong) (null wrong)
  putStrLn "RLV_STATUS_GATE PASS own-rules-only part separator=signs-only order=first-issued all-objects"

-- [RLV-CHANNEL] The answer to a script's question is said in the user's name, on the channel the script gives.  The chat
-- packet has 32 bits for it: a number that does not fit names no channel, the question gets no answer and nothing is said.
-- Nor is anything said on the two channels that people nearby see, 0 and 2147483647 (script errors).
rlvChannelSuite :: IO ()
rlvChannelSuite = do
  st <- newRLVStateData
  saidRef <- newIORef ([] :: [(Int, Text)])
  writeIORef (rlvActions st) $ Just RLVActions
    { rlvaSendChat = \chan line -> modifyIORef' saidRef ((chan, line) :)
    , rlvaForceSit = \_ -> pure (), rlvaUnsit = pure (), rlvaTeleportGlobal = \_ _ _ -> pure ()
    , rlvaAttachPath = \_ _ -> pure (), rlvaDetachPath = \_ _ -> pure (), rlvaRemOutfit = pure ()
    , rlvaDetachItems = \_ -> pure (), rlvaRequestAgentData = pure ()
    , rlvaGetInvWorn = \_ -> pure "", rlvaGetInv = \_ -> pure "", rlvaFindFolder = \_ -> pure ""
    , rlvaWornAtts = pure [], rlvaItemPaths = \_ -> pure [], rlvaWornLayers = pure Nothing
    , rlvaRootOf = \_ -> pure Nothing, rlvaSitTarget = pure Nothing, rlvaSeatDistance = \_ -> pure Nothing }
  let version = "RestrainedLove viewer v3.4.1 (OpenGirl)" :: Text
      ask line = do
        writeIORef saidRef []
        back <- processRLVMessage st line (T.pack (uuidToString (testUuid 0x61))) "collar"
        said <- reverse <$> readIORef saidRef
        pure (back, said)
      -- The witness first: on a channel of 32 bits the answer IS said, on exactly that channel.
      answered = [ ("@version=" <> T.pack (show chan), ([version], [(chan, version)]))
                 | chan <- [2222, -2222, 1, 2147483646, -2147483648] ]
      seenByAll = [ ("@version=" <> chan, ([version], [])) | chan <- ["0", "2147483647"] ]
      noChannel = [ (line, ([], [])) | line <-
        [ "@getstatus:zz;I love my new Owner=4294967296", "@getstatus:zz;/me kneels=4294967296"
        , "@some words=n,getstatus=4294967296", "@getblacklist=4294967296", "@versionnumbl=-4294967296"
        , "@version=4294967296", "@version=-4294967296", "@version=8589934592", "@version=0x100000000"
        , "@version=4294967297", "@version=2147483648", "@version=-2147483649"
        , "@version=18446744073709551616", "@version=18446744073709551617" ] ]
      rows = answered ++ seenByAll ++ noChannel
  wrong <- fmap concat $ forM rows $ \(line, want) -> do
    got <- ask line
    pure [ (line, got) | got /= want ]
  gateAssert ("rlv.channel: " ++ show (length wrong) ++ " wrong: " ++ show wrong) (null wrong)
  putStrLn ("RLV_CHANNEL_GATE PASS answered=" ++ show (length answered) ++ " seen-by-all=" ++ show (length seenByAll)
    ++ " no-channel=" ++ show (length noChannel))

-- | [MAPTILE] The UI is drawn without a colour conversion, so its pictures are stored without one
-- (rendererCreateTextureUI). The World Map's tiles were stored like the world's textures: too dark, twice the memory.
mapTileGateRows :: FilePath -> IO ()
mapTileGateRows root = do
  app <- lines . BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  let upload = take 12 (dropWhile (not . isInfixOf "drainMapTileUploads = do") app)
      storedBy f = any (("<- " ++ f ++ " w h ") `isInfixOf`) upload
  gateAssert ("MAPTILE: how a tile is stored: " ++ show (filter (" w h " `isInfixOf`) upload))
    (storedBy "rendererCreateTextureUI" && not (storedBy "rendererCreateTextureEx"))
  -- A tile is a picture of 256 x 256 for 2^(level-1) regions a side. The map asks for the level whose tile is drawn pixel
  -- for pixel: a finer one looks the same and takes ten times the tiles (255 instead of 25 at 64 pixels a region).
  let pixels = [(px, 256 `div` 2 ^ (WM.panelZoomToApiZoom px - 1)) | px <- WM.mapZoomLevels]
  gateAssert ("MAPTILE: pixels a region (on screen, in the tile): " ++ show pixels) (all (uncurry (==)) pixels)
  putStrLn "CHECK MAPTILE PASS"

-- | [MAPPLACE] One tile now covers up to 64 x 64 regions. At every zoom the gold dot and outline (a search hit, "Show on
-- map"), the green dot (we) and a double click must be on the region that the tiles show at that place, and the region that
-- the map is centred on must be in the middle. A tile that did not come leaves the dark ground: it must not look like open sea.
mapPlaceGateRows :: IO ()
mapPlaceGateRows = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  tps <- newIORef []
  let wms = gsWorldMap gs
      home = (1006, 1003)
      canvas = (601, 481)   -- odd: its middle is between two pixels
      draw = WM.renderWorldMapPanel gs 1 canvas (uncurry handleOf home) "Home" (200, 40, 30) [] (-1)
      handleOf gx gy = gridToRegionHandle (fromIntegral (gx :: Int)) (fromIntegral (gy :: Int))
      actions = ViewerActions { vaTeleportToRegion = \h _ _ _ -> modifyIORef' tps (h :) }
      gold = (1.0, 0.85, 0.2)
      green = (0.2, 1.0, 0.2)
  -- (1023, 1024) and (1024, 1023) are at the edge of a tile at every zoom.
  forM_ [(px, at) | px <- WM.mapZoomLevels, at <- [home, (1003, 1001), (1000, 1000), (1023, 1024), (1024, 1023)]] $ \(px, at) -> do
    uncurry (worldMapShowAt gs) at (Just (200, 40))
    writeIORef (wmsZoom wms) px
    _ <- draw   -- says which tiles are in view
    (x0, x1, y0, y1, level) <- readIORef (wmsTileView wms)
    let keys = [(x, y, level) | x <- [x0 .. x1], y <- [y0 .. y1]]
        side = 2 ^ (level - 1) :: Int
    writeIORef (wmsTileCache wms) (Map.fromList [(k, MTEReady n 0) | (k, n) <- zip keys [1 ..]])
    cmds <- draw
    let shown (x, y) =   -- the regions that the tiles show at this place; two tiles never share one
          [ (tx * side + floor ((x - l) / w * fromIntegral side), ty * side + side - 1 - floor ((y - t) / h * fromIntegral side))
          | DrawImage n l t w h <- cmds, x >= l, x < l + w, y >= t, y < t + h, let (tx, ty, _) = keys !! (fromIntegral n - 1) ]
        dots c = [(x, y) | DrawCircleFilled x y _ r g b <- cmds, (r, g, b) == c]
        cell = fromIntegral px
        outline = [(x + cell / 2, y + cell / 2) | DrawRectFilled x y w h r g b <- cmds, (r, g, b) == gold, w == cell, h == 2] :: [(Float, Float)]
        (midX, midY) = (601 / 2 + (200 / 256 - 0.5) * cell, 481 / 2 + (0.5 - 40 / 256) * cell)   -- the dot of a region in the middle
    writeIORef tps []
    forM_ (dots gold) $ \(x, y) -> handleUIEvents gs actions "Gate" "Resident" [MapDoubleClicked 18100 x y]
    clicked <- readIORef tps
    let label = "MAPPLACE zoom " ++ show px ++ " tile of " ++ show side ++ " region " ++ show at ++ ": "
    gateAssert (label ++ "the gold dot is on " ++ show (map shown (dots gold))) (map shown (dots gold) == [[at]])
    gateAssert (label ++ "the region is not in the middle: its dot is at " ++ show (dots gold) ++ " and not at " ++ show (midX, midY))
      (and [abs (x - midX) <= 0.5 && abs (y - midY) <= 0.5 | (x, y) <- dots gold])
    gateAssert (label ++ "a tile lies between two pixels, its picture is blurred")
      (and [v == fromIntegral (round v :: Int) | DrawImage _ l t _ _ <- cmds, v <- [l, t]])
    gateAssert (label ++ "the double click goes to " ++ show clicked) (clicked == [uncurry handleOf at])
    gateAssert (label ++ "the outline is on " ++ show (map shown outline)) (at == home || take 1 (map shown outline) == [[at]])
    gateAssert (label ++ "we are on " ++ show (map shown (dots green)))
      (all (== [home]) (map shown (dots green)) && (at /= home || length (dots green) == 1))
    writeIORef (wmsTileCache wms) (Map.fromList [(k, MTEFailed) | k <- keys])
    bare <- draw
    gateAssert (label ++ "tiles that did not come are drawn") (null [() | DrawImage {} <- bare])
    gateAssert (label ++ "the ground under them") ([(r, g, b) | DrawRectFilled 0 0 w h r g b <- bare, (w, h) == canvas] == [(0.04, 0.06, 0.09)])
  putStrLn "CHECK MAPPLACE PASS"

-- | [MAPJPEG] A World Map tile comes from a server. Only a whole JPEG of at most 1 MB and 512 x 512 that is here in time
-- is a tile. Everything else is a failed tile, and nothing a server sends may end the viewer or keep it busy.
mapJpegGateRows :: FilePath -> IO ()
mapJpegGateRows root = do
  let file = either error id . B64.decode . BSC.pack
      marker m = BS.pack [0xFF, m]
      -- 32 x 16, red over blue.
      jpg = file $
        "/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAMCAgMCAgMDAwMEAwMEBQgFBQQEBQoHBwYIDAoMDAsKCwsNDhIQDQ4RDgsLEBYQERMU" ++
        "FRUVDA8XGBYUGBIUFRT/2wBDAQMEBAUEBQkFBQkUDQsNFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQUFBQU" ++
        "FBQUFBQUFBT/wAARCAAQACADAREAAhEBAxEB/8QAFQABAQAAAAAAAAAAAAAAAAAAAAf/xAAUEAEAAAAAAAAAAAAAAAAAAAAA/8QA" ++
        "FwEBAQEBAAAAAAAAAAAAAAAAAAkHCP/EABQRAQAAAAAAAAAAAAAAAAAAAAD/2gAMAwEAAhEDEQA/AIEzJ3GAAAlKmCe4AAD/2Q=="
      shortPng = file "iVBORw0KGgoAAAANSUhEUgAAAQAAAAEACAIAAADTED8xAAAAC0lEQVR42mNggAEAAAoAAewkA7kAAAAASUVORK5CYII="
      wholePng = file "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR42mPg5GAHAAA2ABlQSPmGAAAAAElFTkSuQmCC"
      (beforeSize, size) = BS.breakSubstring (marker 0xC0) jpg
      sized :: (Int, Int) -> BS.ByteString
      sized (w, h) = beforeSize <> BS.take 5 size
        <> BS.pack (map fromIntegral [h `div` 256, h `mod` 256, w `div` 256, w `mod` 256]) <> BS.drop 9 size
      (beforeScan, scan) = BS.breakSubstring (marker 0xDA) jpg
      scans n = beforeScan <> BS.concat (replicate n (BS.take (BS.length scan - 2) scan)) <> marker 0xD9
      filled n = jpg <> BS.replicate (n - BS.length jpg) 0
      decoded label ok body = do
        got <- MapTile.decodeMapTile body
        gateAssert ("MAPJPEG: " ++ label ++ ": " ++ either id (\(w, h, _) -> show w ++ " x " ++ show h) got) (ok got)
      taken label = decoded ("taken: " ++ label) isRight
      refused label = decoded ("refused: " ++ label) isLeft
      comesBack label = decoded ("comes back: " ++ label) (const True)
      near :: [Word8] -> [Word8] -> Bool
      near a b = length a == length b && and (zipWith (\p q -> abs (fromIntegral p - fromIntegral q) <= (12 :: Int)) a b)
  picture <- MapTile.decodeMapTile jpg
  let pixel x y = case picture of
        Right (32, 16, p) | StorableVec.length p == 2048 -> [p StorableVec.! ((y * 32 + x) * 4 + c) | c <- [0 .. 3]]
        _ -> []
  gateAssert ("MAPJPEG: the picture, 32 x 16, red over blue: " ++ show [pixel 5 2, pixel 26 13])
    (near (pixel 5 2) [200, 30, 30, 255] && near (pixel 26 13) [30, 30, 200, 255])
  taken "512 x 512" (sized (512, 512))
  mapM_ (\s -> refused ("a header of " ++ show s) (sized s)) [(513, 16), (16, 513), (4096, 4096), (65535, 65535), (0, 16)]
  mapM_ (\n -> refused ("cut off after " ++ show n ++ " of " ++ show (BS.length jpg) ++ " bytes") (BS.take n jpg))
    [0, 1, 2, 150, BS.length jpg - 10, BS.length jpg - 2]
  refused "a PNG with fewer pixels than its header says" shortPng
  refused "the same with a JPEG's end mark behind it" (shortPng <> marker 0xD9)
  refused "a healthy PNG with a JPEG's end mark behind it" (wholePng <> marker 0xD9)
  taken "64 scans" (scans 64)
  refused "65 scans" (scans 65)
  taken "a body of 1 MB" (filled MapTile.mapTileMaxBytes)
  refused "a body of 1 MB and a byte" (filled (MapTile.mapTileMaxBytes + 1))
  -- Damaged on purpose. A picture or a failed tile are both fine here, as long as we are still running.
  comesBack "damaged codes"
    (foldr (\at b -> BS.take at b <> BS.singleton 0xF1 <> BS.drop (at + 1) b) jpg [221, 268])
  comesBack "a damaged table of codes"
    (beforeScan <> BS.pack ([0xFF, 0xC4, 1, 19, 0] ++ replicate 7 0 ++ [255, 1] ++ replicate 7 0) <> BS.replicate 256 0
      <> BS.take 14 scan <> BS.pack [0xFF, 0, 0, 0] <> marker 0xD9)
  reads <- newIORef (0 :: Int)
  endless <- MapTile.bodyUpTo 1000 (modifyIORef' reads (+ 1) >> pure (BS.replicate 100 7))
  readsDone <- readIORef reads
  gateAssert ("MAPJPEG: a body without an end, limit 1000: left after " ++ show readsDone ++ " reads of 100")
    (isNothing endless && readsDone == 11)
  pieces <- newIORef [BS.replicate 600 1, BS.replicate 400 2]
  fits <- MapTile.bodyUpTo 1000 (atomicModifyIORef' pieces (\ps -> (drop 1 ps, BS.concat (take 1 ps))))
  gateAssert "MAPJPEG: a body as long as the limit comes whole" (fits == Just (BS.replicate 600 1 <> BS.replicate 400 2))
  t0 <- Clock.getCurrentTime
  silent <- MapTile.atMost 200000 (MapEx.uninterruptibleMask_ (threadDelay 4000000) >> pure (Just ()))
  waited <- (`Clock.diffUTCTime` t0) <$> Clock.getCurrentTime
  gateAssert ("MAPJPEG: a server that says nothing, limit 0.2 s: given up after " ++ show waited) (isNothing silent && waited < 2)
  broken <- MapTile.atMost 2000000 (throwIO (userError "no route") :: IO (Maybe ()))
  gateAssert "MAPJPEG: a fetch that throws is a failed tile" (isNothing broken)
  app <- lines . BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  let fetcher = take 14 (dropWhile (not . isInfixOf "writeIORef (wmsTileFetcher wms0)") app)
  gateAssert "MAPJPEG: the viewer gets its tiles this way, and decodes no picture by what it says it is"
    (any ("<- fetchMapTile mapTileMgr url" `isInfixOf`) fetcher && not (any ("decodeImage" `isInfixOf`) app))
  putStrLn "CHECK MAPJPEG PASS"

-- | [HUDMATS] 5,000 rebuilds of a HUD with `still` faces that keep their colour and `moving` faces with a new one every
-- time. The list must stay short, the still faces must keep their numbers, every number is freed once and never in use.
-- The same rows run with three broken rules as well and have to notice each of them.
hudMatsGateRows :: IO ()
hudMatsGateRows = do
  forM_ cases $ \c -> let bad = faults hudMatSweep c in gateAssert ("HUDMATS " ++ intercalate "; " bad) (null bad)
  forM_ broken $ \(what, rule) -> gateAssert ("HUDMATS: the rows do not notice a rule that " ++ what)
    (all (not . null . faults rule) cases)
  putStrLn ("CHECK HUDMATS PASS cases=" ++ show (length cases) ++ " broken_rules_noticed=" ++ show (length broken))
 where
  cases = [(1, 1, 1026), (40, 3, 1067), (700, 900, 4800)] :: [(Int, Int, Int)]
  broken =
    [ ("never cleans up", \_ _ -> Nothing)
    , ("frees a material in use", \used list ->
        (\(keep, loose) -> (keep, take 1 (drop (length used `div` 2) used) ++ loose)) <$> hudMatSweep used list)
    , ("frees one twice", \used list -> (\(keep, loose) -> (keep, take 1 loose ++ loose)) <$> hudMatSweep used list)
    , ("gives the faces in use new materials", \used list -> (\_ -> (Map.empty, Map.elems list)) <$> hudMatSweep used list) ]
  faults rule (still, moving, most) =
    let keysOf n = [0 .. still - 1] ++ [1000 * n + k + 1000000 | k <- [0 .. moving - 1]]
        put (list, next) key = case Map.lookup key list of
          Just num -> ((list, next), num)
          Nothing -> ((Map.insert key next list, next + 1), next)
        rebuild (list, next, freed, longest, bad) n =
          let ((list', next'), used) = mapAccumL put (list, next) (keysOf n)
              (list'', loose) = maybe (list', []) id (rule used list')
              now = Set.fromList loose
              wrong = take still used /= take still [1 ..] || any (`Set.member` now) used
                      || Set.size now /= length loose || any (`Set.member` freed) loose
              freed' = Set.union freed now
              bad' = bad + fromEnum wrong
          in freed' `seq` bad' `seq` (list'', next', freed', max longest (Map.size list'), bad')
        (listEnd, nextEnd, freedEnd, longestEnd, badEnd) =
          foldl' rebuild (Map.empty, 1, Set.empty, 0, 0 :: Int) [1 .. if moving > 100 then 60 else 5000 :: Int]
        faces = show still ++ " still and " ++ show moving ++ " changing faces: "
    in [faces ++ "the list got as long as " ++ show longestEnd | longestEnd > most]
       ++ [faces ++ show badEnd ++ " rebuilds that changed or freed a number in use, or freed one twice" | badEnd > 0]
       ++ [ faces ++ "made " ++ show (nextEnd - 1) ++ ", in the list " ++ show (Map.size listEnd) ++ ", freed "
            ++ show (Set.size freedEnd)
          | fromIntegral nextEnd - 1 /= Map.size listEnd + Set.size freedEnd || Set.null freedEnd ]

-- | [POOLFULL] When the card's pool of materials is full, the engine answers 0. That must never be kept as a part's
-- finished material. First the rule itself, then the two modules that keep numbers (read as text: they need the engine).
poolFullGateRows :: FilePath -> IO ()
poolFullGateRows root = do
  let source f = lines . BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "Frame" </> f)
      uses = length . filter ("rememberMaterial " `isInfixOf`)
      around l = any (`isInfixOf` l) ["MatRef (Map.insert", "MatCacheRef (Map.insert"]
      listAfter remember = do
        kept <- newIORef (Map.fromList [(1 :: Int, 70)])
        mapM_ (uncurry (remember kept)) [(2, 71), (3, 0), (1, 0)]
        readIORef kept
  now <- listAfter rememberMaterial
  gateAssert ("POOLFULL: the list of materials holds " ++ show (Map.toList now)) (now == Map.fromList [(1, 70), (2, 71)])
  -- The old code: the rows have to notice it, or they are blind.
  old <- listAfter (\ref key num -> modifyIORef' ref (Map.insert key num))
  gateAssert "POOLFULL: the rows do not notice the old code" (old /= now && all around
    [ "            modifyIORef' hudMatCacheRef (Map.insert key mh)", "              modifyIORef' foliageMatRef (Map.insert texH m)"
    , "                                  modifyIORef' dlfMatRef (Map.insert texH mh)" ])
  draws <- source "DrawLoopBody.hs"
  hud <- source "HudRender.hs"
  gateAssert ("POOLFULL: numbers kept without the rule: " ++ show (filter around (draws ++ hud))) (not (any around (draws ++ hud)))
  gateAssert ("POOLFULL: places that use the rule: " ++ show (uses draws, uses hud)) (uses draws >= 7 && uses hud >= 1)
  gateAssert "POOLFULL: a HUD with a refused face counts as finished"
    (any ("when (mh == INVALID_MATERIAL) $ modifyIORef' hudPendingRef (+ 1)" `isInfixOf`) hud)
  -- [HUDMATS] The rule is tested above. It gets the right numbers only while the HUD part notes every one it draws with,
  -- starts a new list for each rebuild, and cleans up after the new picture was handed over: without one of these lines a
  -- clean-up frees what is on the screen, and every other row stays green.
  let hudCode = filter (not . ("--" `isPrefixOf`) . dropWhile isSpace) hud
      noted = "modifyIORef' hudMatsUsedRef (num :)"
      fresh = "hudMatsUsedRef <- newIORef"
      cleaned = "sweepHudMaterials hudMatCacheRef =<< readIORef hudMatsUsedRef"
      wired code =
        let at what = [i | (i, l) <- zip [0 :: Int ..] code, what `isInfixOf` l]
        in case (at noted, at fresh, at cleaned, at "rendererSubmitHudDraws hud") of
             ([_], [_], [c], submitted@(_ : _)) -> all (< c) submitted
             _ -> False
      without what = filter (not . (what `isInfixOf`)) hudCode
  gateAssert "HUDMATS: HudRender.hs doesn't note its numbers, or cleans up at another place than after the hand-over" (wired hudCode)
  gateAssert "HUDMATS: the row about HudRender.hs does not notice a missing line or another order"
    (not (any (wired . without) [noted, fresh, cleaned]) && not (wired (reverse hudCode)))
  -- [HUDDRAWS] The three places that write a HUD face go through the growing array, and none of them has a limit again.
  let written = length (filter ("putHudDraw hudDraws hidx $" `isInfixOf`) hudCode)
      limits = filter ("512" `isInfixOf`) hudCode
  gateAssert ("HUDDRAWS: HudRender.hs writes a HUD face at " ++ show written ++ " places, limits: " ++ show limits)
    (written == 3 && null limits)
  putStrLn ("CHECK POOLFULL PASS places=" ++ show (uses draws + uses hud))

-- | [HUDDRAWS] The array of the HUD's draw commands had room for 512, and every face past that was left out. 2,000 go
-- in one after the other, as the HUD part writes them; all of them must be there afterwards, in order.
hudDrawsRows :: IO ()
hudDrawsRows = do
  let cmd i = RT.defaultDrawCommand { RT.dcFirstIndex = fromIntegral i, RT.dcMaterial = 7000 + fromIntegral i
                                    , RT.dcWorldRadius = fromIntegral i }
      wanted = map cmd [0 .. 1999 :: Int]
      written put = do
        d <- newHudDraws 512
        atStart <- hudDrawsRoom d
        mapM_ (uncurry (put d)) (zip [0 ..] wanted)
        atEnd <- hudDrawsRoom d
        got <- hudDrawsPtr d >>= peekArray (min 2000 atEnd)
        pure (d, atStart, atEnd, got)
  (draws, roomAtStart, room, back) <- written putHudDraw
  gateAssert ("HUDDRAWS: of 2000 HUD faces only the first " ++ show (length (takeWhile id (zipWith (==) back wanted)))
              ++ " came back") (back == wanted)
  -- The old rule (no room = left out): the row has to notice it, or it is blind.
  (oldDraws, _, _, oldBack) <- written (\d i c -> when (i < 512) (putHudDraw d i c))
  freeHudDraws oldDraws
  gateAssert "HUDDRAWS: the row does not notice faces that are left out" (oldBack == take 512 wanted)
  -- The next rebuild starts at 0 again and has to find the same room.
  putHudDraw draws 0 (cmd 4711)
  first <- hudDrawsPtr draws >>= peekArray 2
  roomAfter <- hudDrawsRoom draws
  gateAssert "HUDDRAWS: a second rebuild wrote to the wrong place or changed the room"
    (first == [cmd 4711, cmd 1] && roomAfter == room && roomAtStart == 512)
  freeHudDraws draws
  putStrLn ("CHECK HUDDRAWS PASS faces=2000 room=" ++ show roomAtStart ++ "->" ++ show room)

-- lane-BUG alpha 2026-11-10, triage A1 + A2 (memory/lanes/lane-BUG_ALPHA_TRIAGE_2026-11-10.md).
-- A1: a new conversation with a LOWER key used to shift a half-typed line into another person's box, because the text
-- boxes were numbered by the place in the key-ordered list. [CHATBOX] 12-22: a line whose Enter came right after such a
-- conversation opened still went to the wrong one. Now each conversation has its own box (Viewer.GUI.ChatPanel).
-- A2: World Map Search (18011) reads the box's LIVE text (18010), not only the text stored at
-- the last Enter. The gate's input buffers are test/Gate/ffi_stubs.c (16 slots, id mod 16, and 1100-1199 with one
-- each), so the engine half of both fixes (own buffers for 1100-1199 and 18010) is NOT checked here.
alphaBugSuite :: IO ()
alphaBugSuite = withFreshDirectory "alpha-bug" $ \_ -> do
  hudDrawsRows
  let session name = IMSession
        { isPartnerName = name
        , isMessages = Seq.empty
        , isScrollBottom = False
        , isUnread = 0
        , isGroup = False
        , isWindowOpen = False
        , isTyping = False
        , isOurTyping = False
        , isMuted = False
        }
      kHigh = uuidBytes (testUuid 0xA0)
      kLow = uuidBytes (testUuid 0x20)
      kLower = uuidBytes (testUuid 0x10)
      kGroup = uuidBytes (testUuid 0xB0)
      draft = "half-typed for High"
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  inventory <- newInventoryState
  writeIORef (gsIMSessions gs) (Map.singleton kHigh (session "Gate High"))
  chats <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled chats) False
  sentRef <- newIORef ([] :: [(LLUUID, Int, String)])
  typingRef <- newIORef ([] :: [(LLUUID, Int)])
  let boxActions = ViewerActions
        { vaSendIM = \_ sess _ text dialog -> modifyIORef' sentRef ((sess, dialog, text) :)
        , vaSendTyping = \_ sess _ state -> modifyIORef' typingRef ((sess, state) :) }
      opens key name = modifyIORef' (gsIMSessions chats) (Map.insert key (session name))
      -- The text boxes of a drawing: the open tab's first, then the pop-out windows'.
      boxesOf cmds = [box | InputTextChat box _ _ <- cmds]
      drawTab key = writeIORef (gsActiveIMTab chats) (Just key) >> boxesOf <$> renderIM chats
      -- Enter: the stand-in engine hands over the text of box 1001, whichever box it was (ffi_stubs.c).
      enter line = mapM_ (\box -> setInputBuf 1001 line
                                   >> handleUIEvents chats boxActions "Gate" "Resident" [TextChanged box])
      same what want got = gateAssert ("chatbox." ++ what ++ ": " ++ show got) (got == want)
      sent what want = atomicModifyIORef' sentRef (\s -> ([], reverse s)) >>= same what want
  opens kHigh "Gate High"
  mine <- drawTab kHigh
  same "one-box-for-the-open-tab" 1 (length mine)
  forM_ mine $ \box -> setInputBuf box draft
  -- Somebody opens a conversation that sorts in front; it is not drawn yet when Enter arrives.
  opens kLow "Gate Low"
  enter "late line" mine
  sent "the-line-goes-where-it-was-typed" [(LLUUID kHigh, 0, "late line")]
  again <- drawTab kHigh
  same "a-conversation-keeps-its-box" mine again
  lows <- drawTab kLow
  texts <- mapM getInputBuf (mine ++ lows)
  same "a-half-typed-line-stays-in-its-box" [draft, ""] texts
  -- Closed between the drawing and the Enter: nothing goes out and the line stays in the box.
  modifyIORef' (gsIMSessions chats) (Map.delete kLow)
  enter "too late" lows
  sent "a-closed-conversation-gets-nothing" []
  kept <- mapM getInputBuf lows
  same "and-the-line-stays-in-the-box" ["too late"] kept
  _ <- drawTab kHigh
  opens kLow "Gate Low"
  lowsAgain <- drawTab kLow
  emptied <- mapM getInputBuf lowsAgain
  same "opened-again-it-has-a-new-empty-box" ([""], False) (emptied, lowsAgain == lows)
  -- A pop-out window has the box of its conversation, and only that one is told that we are typing.
  modifyIORef' (gsIMSessions chats) (Map.adjust (\s -> s { isWindowOpen = True }) kHigh)
  withWindow <- drawTab kLow
  same "a-pop-out-has-the-same-box" (lowsAgain ++ mine) withWindow
  opens kLower "Gate Lower"
  handleTypingIndicators chats boxActions "Gate Resident"
  typing <- readIORef typingRef
  same "typing-is-told-to-the-right-one" [(LLUUID kHigh, 41)] (filter ((== 41) . snd) typing)
  -- The Group Chat panel: the box of the group, and it sends without a click on the tab that is shown first.
  modifyIORef' (gsIMSessions chats) (Map.insert kGroup (session "Gate Group") { isGroup = True })
  guiAddGroupChatSession chats kGroup "Gate Group"
  inPanel <- boxesOf <$> renderGroupChatPanel (const []) chats
  inTab <- drawTab kGroup
  same "the-group-panel-has-the-same-box" (take 1 inTab) inPanel
  enter "hello group" inPanel
  sent "the-group-panel-needs-no-click" [(LLUUID kGroup, 17, "hello group")]
  -- The engine has 100 boxes: with 101 conversations one has none, and no two share one.
  let many = map (uuidBytes . testUuid) [0 .. 100]
  writeIORef (gsIMSessions chats) (Map.fromList [(key, session "Gate Many") | key <- many])
  drawn <- mapM drawTab many
  same "100-boxes" (100, 1) (length (nub (concat drawn)), length (filter null drawn))
  putStrLn "CHAT_BOX_GATE PASS enter=to-the-box's-owner box=kept-until-closed closed=nothing-sent(line-kept) pop-out=same group-panel=same+no-click typing=right-one 101st=none"

  -- [ALERT-TOAST] (lane-DEVFIX 2026-12-08): a simulator alert (AlertMessage / AgentAlertMessage reach wireChat as
  -- sourceType 6) shows ONE toast with its full text; a resident's chat line (sourceType 1) adds none. NEG: master
  -- before this branch added no toast (hlself2 2026-12-07 shots s_003 / s_008: two alerts on stdout, none drawn).
  alertGs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled alertGs) False
  let alertText = "Failed to place object at specified location.  Please try again." :: String
      toastRows = map (\t -> (tnTitle t, tnMessage t))
  wireChat alertGs (\_ -> pure ()) "00000000-0000-0000-0000-000000000000" "" 6 0 alertText
  afterAlert <- toastRows <$> readIORef (gsToasts alertGs)
  gateAssert ("alert.toast.one-with-full-text: " ++ show afterAlert)
    (afterAlert == [(T.pack "Notice", T.pack alertText)])
  wireChat alertGs (\_ -> pure ()) "a0a0a0a0-0000-0000-0000-000000000001" "Gate Resident" 1 1 "hello there"
  afterChat <- toastRows <$> readIORef (gsToasts alertGs)
  gateAssert ("alert.toast.resident-chat-adds-none: " ++ show (length afterChat)) (afterChat == afterAlert)
  putStrLn "ALERT_TOAST_GATE PASS alert=one-toast(full text) resident-chat=no-toast"

  -- Backlog (a) (Envy GO 2026-12-08): Ellie's first-use spot is the CENTRE of the work band.
  -- (1) The pure placement on BoxName's 1136 x 642 client (band 62..607) and on a 3840-wide band, UI
  -- scale 1 (= 1.5 here): the declared SetWindowPos centres the declared size inside the band.
  -- NEG: the same check rejects a spot 40 px to the right. (2) Production: Ellie open with no
  -- engine (work top 0) -> the bounded held builds draw no Ellie window; the first placed build
  -- emits the placement (SetWindowPos, SetWindowSize, SetWindowMinSize) right before her window.
  let placedAt band = case ellieDeclaredPlacement 1.5 band of
        (SetWindowPos x y : SetWindowSize w h : _) -> Just (x, y, w, h)
        _ -> Nothing
      centredIn (bw, bt, bh) (x, y, w, h) =
        abs ((x + w / 2) - bw / 2) < 0.5 && abs ((y + h / 2) - (bt + bh / 2)) < 0.5
          && x >= 0 && y >= bt && y + h <= bt + bh + 0.5
      smallBand = (1136, 62, 545) :: (Float, Float, Float)
      bigBand = (3840, 62, 2000) :: (Float, Float, Float)
      shifted (x, y, w, h) = (x + 40, y, w, h) :: (Float, Float, Float, Float)
  gateAssert ("ellie.centre.small: " ++ show (placedAt smallBand))
    (maybe False (centredIn smallBand) (placedAt smallBand))
  gateAssert ("ellie.centre.big: " ++ show (placedAt bigBand))
    (maybe False (centredIn bigBand) (placedAt bigBand))
  gateAssert "ellie.centre.neg-off-centre-rejected"
    (maybe False (not . centredIn bigBand . shifted) (placedAt bigBand))
  ellieGs <- newGUIStateWith (Map.insert "Ellie" True PanelSpec.defaultPanelState)
  let ellieWin = PanelSpec.panelWindowCommand "Ellie"
      ellieBuild = renderAllPanels ellieGs (landmarksGateContext inventory)
      placementBefore cmds = case break (== ellieWin) cmds of
        (pre, _ : _) -> case reverse pre of
          (SetWindowMinSize _ _ : SetWindowSize _ _ : SetWindowPos x y : _) -> x >= 0 && y >= 0
          _ -> False
        _ -> False
  held <- replicateM workTopDeferLimit ellieBuild
  gateAssert "ellie.centre.held-builds-draw-no-ellie" (all (notElem ellieWin) held)
  placedBuild <- ellieBuild
  gateAssert "ellie.centre.placed-build-has-ellie-once" (length (filter (== ellieWin) placedBuild) == 1)
  gateAssert "ellie.centre.placement-right-before-window" (placementBefore placedBuild)
  putStrLn ("ELLIE_CENTRE_GATE PASS small=" ++ show (placedAt smallBand) ++ " big=" ++ show (placedAt bigBand)
    ++ " neg=off-centre-rejected held=" ++ show workTopDeferLimit ++ " placed=placement-before-window")

  searchRef <- newIORef ([] :: [String])
  let actions = ViewerActions { vaSearchMapName = \r -> modifyIORef' searchRef (r :) }
      wms = gsWorldMap gs
      click = handleUIEvents gs actions "Gate" "Resident" [ButtonClicked 18011]
  setInputBuf 18010 "  Harbor Region "
  click
  live <- readIORef searchRef
  gateAssert ("map.search.reads-live-box: " ++ show live) (live == ["Harbor Region"])
  setInputBuf 18010 ""
  click
  fallback <- readIORef searchRef
  gateAssert ("map.search.empty-box-uses-stored: " ++ show fallback)
    (fallback == ["Harbor Region", "Harbor Region"])
  writeIORef (wmsRegions wms) (Map.singleton (1000, 1001) (MapRegionInfo 1000 1001 "Gate Isle" 0 0 0))
  setInputBuf 18010 "gate isle"
  click
  afterLocal <- readIORef searchRef
  centre <- (,) <$> readIORef (wmsCenterX wms) <*> readIORef (wmsCenterY wms)
  gateAssert ("map.search.known-region-local: " ++ show (afterLocal, centre))
    (afterLocal == fallback && centre == (1000, 1001))
  -- G5 M5 (12-13): a search always ends in words. Found: the note says so and the region is outlined.
  noteLocal <- readIORef (wmsSearchNote wms)
  foundLocal <- readIORef (wmsFoundRegion wms)
  gateAssert ("map.search.found-note: " ++ show (noteLocal, foundLocal))
    (noteLocal == "Found Gate Isle" && foundLocal == Just (1000, 1001))
  -- HUNTC 12-21: each loaded tile holds a texture + one of the UI's descriptor sets, so a long browse must free the
  -- tiles nobody sees. 30 pans of 5 columns over full land: what is on screen stays, the rest stays bounded.
  let pan (x, loaded, peak) =
        let onScreen = [(tx, ty, 1) | tx <- [x .. x + 19], ty <- [0 .. 11]]
            now      = loaded ++ filter (`notElem` loaded) onScreen
            gone     = WM.mapTilesToFree (x, x + 19, 0, 11, 1) now
            kept     = filter (`notElem` gone) now
        in (x + 5, kept, if all (`elem` kept) onScreen then max peak (length kept) else maxBound)
      (_, _, tilePeak) = iterate pan (0 :: Int, [], 0 :: Int) !! 30
  gateAssert ("map.tiles.bounded: " ++ show tilePeak) (tilePeak <= 240 + 300)
  gateAssert "map.tiles.few-hidden-stay" (null (WM.mapTilesToFree (0, 19, 0, 11, 1) [(x, 0, 2) | x <- [1 .. 300]]))
  let tileKeys = [(x, y, 1) | x <- [0 .. 29], y <- [0 .. 29]]
  writeIORef (wmsTileView wms) (0, 9, 0, 9, 1)
  writeIORef (wmsTileCache wms) (Map.fromList [(k, MTEReady 7 n) | (k, n) <- zip tileKeys [1 ..]])
  WM.worldMapTrimTiles wms
  tilesLeft <- Map.keys <$> readIORef (wmsTileCache wms)
  retired <- readIORef (wmsTileRetire wms)
  gateAssert ("map.tiles.trim-retires-textures: " ++ show (length tilesLeft, length retired))
    (length tilesLeft == 700 && length retired == 200 && all (`elem` tilesLeft) [(x, y, 1) | x <- [0 .. 9], y <- [0 .. 9]])
  WM.worldMapDropTiles wms
  dropped <- (,) <$> (Map.null <$> readIORef (wmsTileCache wms)) <*> (length <$> readIORef (wmsTileRetire wms))
  gateAssert ("map.tiles.reload-retires-all: " ++ show dropped) (dropped == (True, 900))
  writeIORef (wmsTileRetire wms) []
  -- G5 M5b (12-13): the found region STAYS centred when the map draws while we stand elsewhere (the
  -- old per-frame fetch reset the centre to our region the next frame); only an OPEN centres on us;
  -- "Show on map" (worldMapShowAt) centres on its target with a gold dot and stays there too.
  let homeHandle = gridToRegionHandle 990 990
      renderAtHome = WM.renderWorldMapPanel gs 1 (600, 480) homeHandle "Home" (10, 20, 30) [] (-1)
      centreNow = (,) <$> readIORef (wmsCenterX wms) <*> readIORef (wmsCenterY wms)
  _ <- renderAtHome
  stayed <- centreNow
  gateAssert ("map.centre.found-stays: " ++ show stayed) (stayed == (1000, 1001))
  mapWasOpen <- Map.findWithDefault False "WorldMap" <$> readIORef (gsPanelOpen gs)
  when mapWasOpen $ guiTogglePanel gs "WorldMap"
  guiTogglePanel gs "WorldMap"   -- open
  _ <- renderAtHome
  openedAt <- centreNow
  openedFound <- readIORef (wmsFoundRegion wms)
  gateAssert ("map.centre.open-centres-on-us: " ++ show (openedAt, openedFound))
    (openedAt == (990, 990) && isNothing openedFound)
  worldMapShowAt gs 1005 1002 (Just (12, 34))
  _ <- renderAtHome
  shownAt <- centreNow
  shownMark <- (,) <$> readIORef (wmsFoundRegion wms) <*> readIORef (wmsTargetPos wms)
  gateAssert ("map.centre.show-at-stays: " ++ show (shownAt, shownMark))
    (shownAt == (1005, 1002) && shownMark == (Just (1005, 1002), Just (12, 34)))
  -- PLANT: the old rule (every fetch re-centred on our region) over the same state snaps the target away.
  writeIORef (wmsCentreOnSelf wms) True
  _ <- renderAtHome
  planted <- centreNow
  putStrLn ("map.centre.plant old-snap-to-our-region moves the centre to " ++ show planted)
  gateAssert "map.centre.plant-old-rule-snaps" (planted == (990, 990))
  unless mapWasOpen $ guiTogglePanel gs "WorldMap"   -- back to how this block found it
  -- A grid search with no matching reply says "not found" once its timeout passes (the panel's render).
  setInputBuf 18010 "Nowhere Land"
  click
  searchingNote <- readIORef (wmsSearchNote wms)
  writeIORef (wmsSearchStarted wms) (-1000)   -- sent "long ago": past WM.mapSearchTimeoutSecs
  _ <- WM.renderWorldMapPanel gs 1 (600, 480) 0 "Gate Region" (10, 20, 30) [] (-1)
  timedOutNote <- readIORef (wmsSearchNote wms)
  stillPending <- readIORef (wmsPendingSearch wms)
  canvas <- readIORef (wmsCanvasSize wms)
  gateAssert ("map.search.not-found-note: " ++ show (searchingNote, timedOutNote, stillPending))
    (searchingNote == "Searching for \"Nowhere Land\"..."
     && timedOutNote == "No region named \"Nowhere Land\" found" && isNothing stillPending)
  -- G5 M1: the double-click handler converts with the canvas the map was drawn with.
  gateAssert ("map.canvas.recorded: " ++ show canvas) (canvas == (600, 480))
  putStrLn "MAP_SEARCH_GATE PASS live-box=grid-search empty-box=stored-text known-region=local-centre found/not-found=said canvas=recorded centre=stays(found,show-at) open=centres-on-us plant=old-snap-caught"

  -- A12 (alpha 11-11): /pay name amount and /leave act only on an exact name (any case) or on the
  -- ONE name containing the typed text; they used to take the first name containing it. A typed
  -- chat line reaches handleChatInput through TextChanged 1001, whose text the gate's
  -- last-input stub reads from input slot 1001 (ffi_stubs.c).
  -- lane-PAY r2 (Envy READ 11-13, P4): /pay never sends by itself. It opens the Pay window with the amount filled in
  -- (the Pay button, which shows the exact amount, sends), and it uses the Pay window's parser (1 .. 2^31-1).
  payRef <- newIORef ([] :: [(LLUUID, Bool, Int)])
  leaveRef <- newIORef ([] :: [LLUUID])
  slashAskRef <- newIORef ([] :: [LLUUID])
  let nearby name n = NearbyAvatar
        { naUUID = T.pack (uuidToString (testUuid n)), naName = name, naX = 0, naY = 0, naZ = 0 }
      grp name n = GroupInfo { giGroupId = uuidToString (testUuid n), giName = name, giTitle = "" }
      chatActions = ViewerActions
        { vaSendPay = \u isAv amt -> modifyIORef' payRef ((u, isAv, amt) :)
        , vaLeaveGroup = \u -> modifyIORef' leaveRef (u :)
        , vaRequestPayPrice = \u -> modifyIORef' slashAskRef (u :)
        }
      typeLine line = do
        setInputBuf 1001 line
        handleUIEvents gs chatActions "Gate" "Resident" [TextChanged 1001]
      payOpen = fmap (\d -> (pdTargetUUID d, pdIsAvatar d, pdPrefill d)) <$> readIORef (gsPayDialog gs)
  writeIORef (gsNearby gs) [nearby "Anna Lee" 0x30, nearby "Ann" 0x40, nearby "Alberta Gate" 0x50]
  typeLine "/pay a 100"
  manyPaid <- readIORef payRef
  manyOpen <- payOpen
  gateAssert ("pay.many-matches-opens-nothing: " ++ show (length manyPaid, manyOpen)) (null manyPaid && isNothing manyOpen)
  typeLine "/pay ANN 3"
  exactOpen <- payOpen
  exactPaid <- readIORef payRef
  gateAssert ("pay.exact-name-opens-pay-prefilled: " ++ show (exactOpen, length exactPaid))
    (exactOpen == Just (testUuid 0x40, True, Just "3") && null exactPaid)
  typeLine "/pay albert 7"
  oneOpen <- payOpen
  onePaid <- readIORef payRef
  gateAssert ("pay.one-match-opens-pay-prefilled: " ++ show (oneOpen, length onePaid))
    (oneOpen == Just (testUuid 0x50, True, Just "7") && null onePaid)
  guiClosePayDialog gs
  writeIORef (gsPickedObject gs) $ Just PickedObject
    { poLocalID = 7, poFullID = testUuid 0xB0, poName = "Gate Jar", poPosX = 0, poPosY = 0, poPosZ = 0
    , poType = "Prim", poOwnerUUID = "", poDescription = "", poGroupUUID = "", poOwnerMask = 0
    , poNextOwnerMask = 0, poSaleType = 0, poSalePrice = 0 }
  forM_ ["/pay -5", "/pay 0", "/pay 2147483648", "/pay 4294967297", "/pay 1,50", "/pay albert 4294967297"] typeLine
  badOpen <- payOpen
  badPaid <- readIORef payRef
  gateAssert ("pay.slash-pay-refuses-bad-amounts: " ++ show (badOpen, length badPaid)) (isNothing badOpen && null badPaid)
  typeLine "/pay 25"
  okOpen <- payOpen
  okPaid <- readIORef payRef
  slashAsked <- readIORef slashAskRef
  gateAssert ("pay.slash-pay-opens-prefilled-never-sends: " ++ show (okOpen, length okPaid, slashAsked))
    (okOpen == Just (testUuid 0xB0, False, Just "25") && null okPaid && slashAsked == [testUuid 0xB0])
  guiClosePayDialog gs
  writeIORef (gsPickedObject gs) Nothing
  writeIORef (gsGroups gs) [grp "Gate Builders Club" 0x60, grp "Gate Builders" 0x70]
  typeLine "/leave gate"
  manyLeft <- readIORef leaveRef
  groupsKept <- map giName <$> readIORef (gsGroups gs)
  gateAssert ("leave.many-matches-leaves-none: " ++ show groupsKept) (null manyLeft && length groupsKept == 2)
  typeLine "/leave gate builders"
  exactLeft <- readIORef leaveRef
  groupsAfter <- map giName <$> readIORef (gsGroups gs)
  gateAssert ("leave.exact-name-wins: " ++ show groupsAfter)
    (exactLeft == [testUuid 0x70] && groupsAfter == ["Gate Builders Club"])
  putStrLn "PAY_LEAVE_GATE PASS pay-many=nobody pay-exact=opens-pay pay-one=opens-pay slash-pay=parser+opens-never-sends leave-many=none leave-exact=wins"

  -- lane-PAY (owner DM 11-12: "Payment amounts other than the default that open up under pay still don't
  -- register"). The real handlers + the Pay window's renderer, with the gate's engine input-box stubs (slot =
  -- id % 16; 17050 -> 10, chat 1001 -> 9): no packet leaves the gate, vaSendPay only records.
  -- r2 (Envy READ 11-13, P1-P6). Every check is "what the window shows" against "what Pay sends":
  --   1. a typed amount with NO Enter is what Pay sends, and the Pay button says it (P6); an empty box draws no Pay;
  --   2. an empty box sends nothing, even after an earlier Enter (P2); Pay sends only the amount the button showed (P6);
  --   3. a person keeps the standard buttons and asks nothing;
  --   4. an object: RequestPayPrice on open, NO box / Pay / buttons until its reply (P3); a reply hand-built per the
  --      public template (ObjectID, DefaultPayPrice S32, ButtonData count + S32 each) sets ITS buttons and default;
  --   5. a reply never replaces an amount already in the box; a late or repeated reply changes nothing (P1);
  --   6. no reply: ONE re-request after the timeout, then "didn't send its pay amounts", no box, nothing payable (P3);
  --   7. PAY_HIDE hides the box and Pay; a reply for another object changes nothing;
  --   8. the window fits its content and Cancel is in it in every state (Envy 11-13);
  --   9. Pay on its own row, SameLine only between the quick buttons, quick buttons wrap (rehearsal L2, 11-13).
  -- NEGCTLs (S24 T1, Envy READ r2): the P1, P3 and P6 rows each run a second time with r1's code put back at the guard
  -- the fix added (r1 = 17417dbe2, where those bugs were found), and must FAIL; each prints a NEGCTL line with both
  -- runs. d151ef05a cannot run these rows: it has no RequestPayPrice / PayPriceReply and no shown-amount check.
  -- A paying button counts after 0.7 s on screen (PanelState.guiPayDrawn; its own rows: gui-click-selftest P12-P17).
  -- drawPay = the frame a person sees who looked that long: drawn, aged, drawn again.
  let drawPay = do
        _ <- renderPayDialog gs
        modifyIORef' (gsPayShown gs) (Map.map (\p -> p { psSeen = 1 }))
        renderPayDialog gs
  paidRef <- newIORef ([] :: [(LLUUID, Bool, Int)])
  askedRef <- newIORef ([] :: [LLUUID])
  let payActions = chatActions
        { vaSendPay = \u isAv amt -> modifyIORef' paidRef ((u, isAv, amt) :)
        , vaRequestPayPrice = \u -> modifyIORef' askedRef (u :)
        }
      payEvents = handleUIEvents gs payActions "Gate" "Resident"
      -- the quick buttons are ButtonWrap since rehearsal L2 (a person's row wraps instead of clipping); a plain
      -- Button in that id range still counts, so this helper reads frames from before and after the change
      quick cmds = [ lbl | c <- cmds, Just (bid, lbl) <- [quickBtn c], bid >= 17010, bid < 17015 ]
      quickBtn c = case c of
        Button bid lbl -> Just (bid, lbl)
        ButtonWrap bid lbl -> Just (bid, lbl)
        _ -> Nothing
      hasBox cmds = InputText 17050 "" `elem` cmds
      payLabel cmds = listToMaybe [ lbl | Button 17000 lbl <- cmds ]
      payIs amt = Just ("Pay L$" <> T.pack (show (amt :: Int)) <> "###pay17000")
      says t cmds = not (null [ () | ColorText s _ _ _ <- cmds, s == t ])
      paidCount = length <$> readIORef paidRef
      askedAt = maybe 0 pdAskedAt <$> readIORef (gsPayDialog gs)
      person = testUuid 0x80
      jar = testUuid 0x90
      otherJar = testUuid 0xA0
      quietJar = testUuid 0xC0
      s32le :: Int -> [Word8]
      s32le v = [ fromIntegral ((v `div` (256 ^ k)) `mod` 256) | k <- [0 .. 3 :: Int] ]
      replyFor u dflt btns = BS.pack (rawUuid u ++ s32le dflt ++ [fromIntegral (length btns)] ++ concatMap s32le btns)
      applyReply bytes = case decodePayPriceReply bytes of
        Just pp -> guiApplyPayPrice gs pp
        Nothing -> gateAssert "pay.reply-decodes" False >> pure False
  -- 1 + 3: a person, typed 25, no Enter
  setInputBuf 17050 "999"                          -- the last payee's leftover text in the engine box
  openPayDialog gs payActions person "Ann Gate" True
  personCmds <- drawPay                 -- first frame: the box starts empty, so no Pay button yet
  cleared <- getInputBuf 17050
  setInputBuf 17050 "25"                           -- typed; Enter never pressed
  typedCmds <- drawPay                  -- next frame: the button says what it sends
  payEvents [ButtonClicked 17000]
  paidTyped <- readIORef paidRef
  askedPerson <- readIORef askedRef
  gateAssert ("pay.typed-no-enter-is-sent-and-shown: " ++ show (cleared, payLabel typedCmds, paidTyped))
    (cleared == "" && payLabel typedCmds == payIs 25 && paidTyped == [(person, True, 25)])
  gateAssert ("pay.person-standard-buttons-no-request: " ++ show (quick personCmds, askedPerson, payLabel personCmds))
    (quick personCmds == ["L$1", "L$10", "L$50", "L$100", "L$500"] && hasBox personCmds && null askedPerson
      && payLabel personCmds == Nothing && says "Type an amount (L$1 or more)" personCmds)
  -- 2: an empty box after an Enter-saved 500 sends nothing (P2)
  openPayDialog gs payActions person "Ann Gate" True
  _ <- drawPay
  setInputBuf 17050 "500"
  atomicModifyIORef' (gsPayDialog gs) (\m -> (fmap (\d -> d { pdAmount = "500" }) m, ()))  -- what Enter saves
  _ <- drawPay
  setInputBuf 17050 ""                             -- changed their mind: the box is cleared
  emptyCmds <- drawPay
  nE0 <- paidCount
  payEvents [ButtonClicked 17000]
  nE1 <- paidCount
  gateAssert ("pay.empty-box-sends-nothing: " ++ show (payLabel emptyCmds, nE1 - nE0))
    (payLabel emptyCmds == Nothing && nE1 == nE0)
  -- P6 (+ NEGCTL, S24 T1): the button is drawn for L$500, the box changes to 50 before the click lands: nothing is
  -- sent. `beforeClick` runs between the change and the click; r2 passes nothing. The NEGCTL puts back r1's Pay
  -- handler there (17417dbe2 EventHandlers.hs:1887-1898: it sent the live box with no check against the label), by
  -- making the shown amount follow the live box, and the same row must then FAIL.
  let staleLabelRun beforeClick = do
        openPayDialog gs payActions person "Ann Gate" True
        _ <- drawPay
        setInputBuf 17050 "500"
        drawn <- drawPay                -- the button says L$500 ...
        setInputBuf 17050 "50"                     -- ... and the box changes before the click lands
        beforeClick
        n0 <- paidCount
        payEvents [ButtonClicked 17000]
        n1 <- paidCount
        sent <- take (n1 - n0) <$> readIORef paidRef
        guiClosePayDialog gs
        setInputBuf 17050 ""
        pure (payLabel drawn, sent)
      staleLabelHolds (lbl, sent) = lbl == payIs 500 && null sent
      r1NoLabelCheck = do
        live <- getInputBuf 17050
        atomicModifyIORef' (gsPayDialog gs) (\m -> (fmap (\d -> d { pdShownPay = PayPrice.payAmountToSend live }) m, ()))
        open <- readIORef (gsPayDialog gs)         -- r1 had no 0.7 s rule either
        forM_ ((,) <$> open <*> PayPrice.payAmountToSend live) $ \(d, amt) ->
          modifyIORef' (gsPayShown gs) (Map.adjust (\p -> p { psWhat = payWhat d amt }) 17000)
  staleR2 <- staleLabelRun (pure ())
  gateAssert ("pay.stale-label-sends-nothing: " ++ show staleR2) (staleLabelHolds staleR2)
  staleR1 <- staleLabelRun r1NoLabelCheck
  gateAssert ("pay.NEGCTL-stale-label-row-must-fail-on-r1-handler: " ++ show staleR1) (not (staleLabelHolds staleR1))
  putStrLn ("NEGCTL fault=pay-p6-r1-handler-no-label-check caught=True row=pay.stale-label-sends-nothing r2="
            ++ show staleR2 ++ " r1=" ++ show staleR1)
  openPayDialog gs payActions person "Ann Gate" True
  _ <- drawPay
  payEvents [ButtonClicked 17012]
  paidQuick <- readIORef paidRef
  gateAssert ("pay.person-quick-slot: " ++ show (take 1 paidQuick)) (take 1 paidQuick == [(person, True, 50)])
  -- 4: an object; nothing to pay with until its reply. The reply = DefaultPayPrice 25, buttons [PAY_DEFAULT, PAY_HIDE, 50, 0]
  openPayDialog gs payActions jar "Tip Jar" False
  waitCmds <- drawPay
  asked <- readIORef askedRef
  setInputBuf 17050 "40"                           -- even text in the engine box pays nothing while waiting
  _ <- drawPay
  nW0 <- paidCount
  payEvents [ButtonClicked 17000, ButtonClicked 17010]
  nW1 <- paidCount
  setInputBuf 17050 ""
  gateAssert ("pay.object-asks-then-waits-no-box: " ++ show (asked, quick waitCmds, hasBox waitCmds, nW1 - nW0))
    (asked == [jar] && null (quick waitCmds) && not (hasBox waitCmds) && payLabel waitCmds == Nothing
      && says "Getting prices..." waitCmds && nW1 == nW0)
  foreignOk <- applyReply (replyFor otherJar 7 [3, 4, 5, 6])
  stillWait <- drawPay
  gateAssert ("pay.foreign-reply-ignored: " ++ show (foreignOk, quick stillWait, hasBox stillWait))
    (not foreignOk && null (quick stillWait) && not (hasBox stillWait))
  appliedOk <- applyReply (replyFor jar 25 [-2, -1, 50, 0])
  jarCmds <- drawPay
  jarBox <- getInputBuf 17050
  gateAssert ("pay.object-reply-buttons-and-default: " ++ show (appliedOk, quick jarCmds, jarBox, payLabel jarCmds))
    (appliedOk && quick jarCmds == ["L$1", "L$50"] && jarBox == "25" && hasBox jarCmds && payLabel jarCmds == payIs 25)
  payEvents [ButtonClicked 17000]                  -- untouched box: the object's default amount
  paidDefault <- readIORef paidRef
  openPayDialog gs payActions jar "Tip Jar" False
  _ <- applyReply (replyFor jar 25 [-2, -1, 50, 0])
  _ <- drawPay
  payEvents [ButtonClicked 17011]                  -- slot 1 shown = the object's L$50
  paidSlot <- readIORef paidRef
  gateAssert ("pay.object-default-and-slot: " ++ show (take 2 paidSlot))
    (take 1 paidDefault == [(jar, False, 25)] && take 1 paidSlot == [(jar, False, 50)])
  -- 5 (P1): /pay 5 put 5 in the box; the reply's default 100 does not replace it
  openPayDialogWith gs payActions jar "Tip Jar" False "5"
  _ <- drawPay
  _ <- applyReply (replyFor jar 100 [-2, -2, -2, -2])
  keptCmds <- drawPay
  keptBox <- getInputBuf 17050
  payEvents [ButtonClicked 17000]
  paidKept <- readIORef paidRef
  gateAssert ("pay.reply-never-replaces-typed: " ++ show (keptBox, payLabel keptCmds, take 1 paidKept))
    (keptBox == "5" && payLabel keptCmds == payIs 5 && take 1 paidKept == [(jar, False, 5)])
  -- 5 (P1): the default filled 25, the user typed 7, then the reply arrives again (resent): still 7.
  -- NEGCTL (S24 T1): the same row with r1's reply handling must FAIL. r1's guiApplyPayPrice (17417dbe2
  -- PanelState.hs:2997-3011) applied EVERY reply for the open object window and put its default in pdPrefill, which
  -- the renderer forces into the box; it is transcribed here as r1ApplyReply and fed the same bytes.
  let r1ApplyReply bytes = case decodePayPriceReply bytes of
        Nothing -> pure False
        Just pp -> atomicModifyIORef' (gsPayDialog gs) $ \mpd -> case mpd of
          Just pd | not (pdIsAvatar pd) && pdTargetUUID pd == PayPrice.ppObjectID pp ->
            let field = PayPrice.objectAmountField (PayPrice.ppDefault pp)
            in ( Just pd { pdButtons = PayPrice.objectPayButtons (PayPrice.ppButtons pp)
                         , pdAwaitingPrice = False
                         , pdShowAmount = field /= PayPrice.AmountHidden
                         , pdPrefill = case field of
                             PayPrice.AmountPrefill d -> Just (T.pack (show d))
                             PayPrice.AmountEmpty     -> pdPrefill pd
                             PayPrice.AmountHidden    -> Just "" }
               , True )
          other -> (other, False)
      repeatedReplyRun reply = do
        openPayDialog gs payActions jar "Tip Jar" False
        _ <- drawPay
        _ <- reply (replyFor jar 25 [-2, -1, 50, 0])
        _ <- drawPay
        setInputBuf 17050 "7"
        dupOk <- reply (replyFor jar 25 [-2, -1, 50, 0])
        dupCmds <- drawPay
        dupBox <- getInputBuf 17050
        setInputBuf 17050 ""                       -- and a cleared box stays cleared on yet another copy
        dup2Ok <- reply (replyFor jar 25 [-2, -1, 50, 0])
        dup2Cmds <- drawPay
        dup2Box <- getInputBuf 17050
        setInputBuf 17050 "7"
        _ <- drawPay
        n0 <- paidCount
        payEvents [ButtonClicked 17000]
        n1 <- paidCount
        sent <- take (n1 - n0) <$> readIORef paidRef
        guiClosePayDialog gs
        setInputBuf 17050 ""
        pure (dupOk, dupBox, payLabel dupCmds, dup2Ok, dup2Box, payLabel dup2Cmds, sent)
      repeatedReplyHolds (dupOk, dupBox, l1, dup2Ok, dup2Box, l2, sent) =
        not dupOk && dupBox == "7" && l1 == payIs 7 && not dup2Ok && dup2Box == "" && l2 == Nothing
          && sent == [(jar, False, 7)]
  dupR2 <- repeatedReplyRun applyReply
  gateAssert ("pay.late-or-repeated-reply-changes-nothing: " ++ show dupR2) (repeatedReplyHolds dupR2)
  dupR1 <- repeatedReplyRun r1ApplyReply
  gateAssert ("pay.NEGCTL-repeated-reply-row-must-fail-on-r1-apply: " ++ show dupR1) (not (repeatedReplyHolds dupR1))
  putStrLn ("NEGCTL fault=pay-p1-r1-reply-applies-every-time caught=True row=pay.late-or-repeated-reply-changes-nothing r2="
            ++ show dupR2 ++ " r1=" ++ show dupR1)
  -- 6 (P3): no reply. One re-request after the timeout, then the explicit state; a reply after that is ignored.
  -- NEGCTL (S24 T1): the same row with r1's wait must FAIL. r1 (17417dbe2) had no wait timer at all (no payPriceTick,
  -- no priceWaitStep: the window waited for a reply forever), so the NEGCTL runs the row with a tick that does nothing.
  let quietAsks = length . filter (== quietJar) <$> readIORef askedRef
      noReplyRun tick = do
        base <- quietAsks
        openPayDialog gs payActions quietJar "Quiet Jar" False
        _ <- drawPay
        t0 <- askedAt
        tick (t0 + 1)                              -- still within the timeout
        asked1 <- subtract base <$> quietAsks
        tick (t0 + 6)                              -- ONE more request
        asked2 <- subtract base <$> quietAsks
        t1 <- askedAt
        tick (t1 + 6)                              -- still nothing: give up
        tick (t1 + 60)                             -- and never ask again
        asked3 <- subtract base <$> quietAsks
        qCmds <- drawPay
        lateOk <- applyReply (replyFor quietJar 25 [-2, -2, -2, -2])
        lCmds <- drawPay
        setInputBuf 17050 "40"
        n0 <- paidCount
        payEvents [ButtonClicked 17000, ButtonClicked 17010]
        n1 <- paidCount
        guiClosePayDialog gs
        setInputBuf 17050 ""
        pure ((asked1, asked2, asked3, lateOk, n1 - n0), qCmds, lCmds)
      noReplyHolds ((asked1, asked2, asked3, lateOk, nSent), qCmds, lCmds) =
        asked1 == 1 && asked2 == 2 && asked3 == 2
          && says "This object didn't send its pay amounts. Try again." qCmds
          && not (hasBox qCmds) && null (quick qCmds) && payLabel qCmds == Nothing
          && not lateOk && not (hasBox lCmds) && null (quick lCmds) && nSent == 0
      noReplyObs (o, qCmds, _) = (o, says "This object didn't send its pay amounts. Try again." qCmds)
  quietR2@(_, quietCmds, lateCmds) <- noReplyRun (payPriceTick gs payActions)
  gateAssert ("pay.no-reply-asks-once-more-then-says-so: " ++ show (noReplyObs quietR2)) (noReplyHolds quietR2)
  quietR1 <- noReplyRun (\_ -> pure ())
  gateAssert ("pay.NEGCTL-no-reply-row-must-fail-on-r1-no-timer: " ++ show (noReplyObs quietR1)) (not (noReplyHolds quietR1))
  putStrLn ("NEGCTL fault=pay-p3-r1-no-wait-timer caught=True row=pay.no-reply-asks-once-more-then-says-so"
            ++ " r2=(asks1,asks2,asks3,lateApplied,sends),saysSo=" ++ show (noReplyObs quietR2)
            ++ " r1=" ++ show (noReplyObs quietR1))
  -- 7: PAY_HIDE everywhere
  openPayDialog gs payActions jar "Tip Jar" False
  _ <- applyReply (replyFor jar (-1) [-1, -1, -1, -1])
  hideCmds <- drawPay
  setInputBuf 17050 "40"
  before <- paidCount
  payEvents [ButtonClicked 17000, ButtonClicked 17010]
  after <- paidCount
  gateAssert ("pay.hidden-box-pays-nothing: " ++ show (quick hideCmds, hasBox hideCmds, after - before))
    (null (quick hideCmds) && not (hasBox hideCmds) && after == before
      && says "This object offers no pay amounts." hideCmds)
  guiClosePayDialog gs
  setInputBuf 17050 ""
  -- 8 (Envy 11-13: "Cancel must always be reachable on a money dialog"). Every frame above fits the window to
  -- its content: FitWindowToContentAt 400 250 in this viewport, then SetWindowSizeAlways 300 0, right ahead of
  -- the window, so no height saved in the layout file can cut Cancel off (r2's SetWindowSize was FirstUseEver).
  -- Cancel is inside the window in every state, and Cancel while waiting closes it and sends nothing.
  (vw, vh) <- readIORef (gsWindowSize gs)
  let payWin = PanelSpec.panelWindowCommand "PayDialog"
      fitsContent cmds = case break (== payWin) cmds of
        ([FitWindowToContentAt x y w h, SetWindowSizeAlways 300 0], _ : _) -> (x, y, w, h) == (400, 250, vw, vh)
        _ -> False
      hasCancel cmds = Button 17001 "Cancel" `elem` takeWhile (/= EndWindow) (drop 1 (dropWhile (/= payWin) cmds))
      payStates = [ ("person", personCmds), ("person-typed", typedCmds), ("waiting", waitCmds), ("reply", jarCmds)
                  , ("typed-over-reply", keptCmds), ("no-reply", quietCmds), ("late-reply", lateCmds)
                  , ("pay-hide", hideCmds) ]
      badStates = [ n | (n, c) <- payStates, not (fitsContent c && hasCancel c) ]
      r2Frame = [SetWindowPos 400 250, SetWindowSize 300 0, payWin, Button 17001 "Cancel", EndWindow]
      noCancel = filter (/= Button 17001 "Cancel") hideCmds
  gateAssert ("pay.window-fits-content-cancel-in-every-state: bad=" ++ show badStates) (null badStates)
  gateAssert "pay.NEGCTRL-r2-firstuse-size-fails-the-fit-check" (not (fitsContent r2Frame) && hasCancel r2Frame)
  gateAssert "pay.NEGCTRL-frame-without-cancel-fails" (fitsContent noCancel && not (hasCancel noCancel))
  -- 9 (rehearsal L2, BoxName 11-13, Envy GO): on 08ccabcd a typed amount drew `SameLine, Button 17000` after the box,
  -- which takes the auto-resize default item width (~288 px) in the 300 px window, so "Pay L$25" sat past the right
  -- edge; the quick buttons also ended in a SameLine that put the next Separator on their row. This gate sees UICmd
  -- lists, not ImGui rects, so the row is a STRUCTURAL proxy: no SameLine right before Pay, Cancel, a Separator or
  -- EndWindow; the quick buttons are ButtonWrap; a typed amount still shows Pay. The real-layout proof is the BoxName shot.
  -- NEGCTRL: today's typed frame with 08ccabcd's emission put back (plain Button + trailing SameLine per quick
  -- button, SameLine before Pay; Panels.hs:4408-4418 at 08ccabcde) must fail the row check.
  let inWin cmds = takeWhile (/= EndWindow) (drop 1 (dropWhile (/= payWin) cmds)) ++ [EndWindow]
      breaksRow c = case c of
        Button 17000 _ -> True
        Button 17001 _ -> True
        Separator -> True
        EndWindow -> True
        _ -> False
      badSameLine cmds = [ nxt | (SameLine, nxt) <- zip (inWin cmds) (drop 1 (inWin cmds)), breaksRow nxt ]
      plainQuick cmds = [ bid | Button bid _ <- inWin cmds, bid >= 17010, bid < 17015 ]
      rowOk cmds = null (badSameLine cmds) && null (plainQuick cmds)
      rowBad = [ n | (n, c) <- payStates, not (rowOk c) ]
      typedNoPay = [ n | (n, c) <- payStates, n `elem` ["person-typed", "typed-over-reply"], isNothing (payLabel c) ]
      old08 c = case c of
        ButtonWrap bid l | bid >= 17010 && bid < 17015 -> [Button bid l, SameLine]
        Button 17000 l -> [SameLine, Button 17000 l]
        SameLine -> []
        _ -> [c]
      typed08 = concatMap old08 typedCmds
  gateAssert ("pay.pay-own-row-quick-wrap-no-sameline-before-pay-cancel-separator: bad=" ++ show rowBad
              ++ " typedWithoutPay=" ++ show typedNoPay)
    (null rowBad && null typedNoPay)
  gateAssert ("pay.NEGCTRL-08ccabcd-typed-frame-fails-the-row-check: " ++ show (badSameLine typed08, plainQuick typed08))
    (not (rowOk typed08) && payLabel typed08 /= Nothing)
  -- 9b (Envy 14:0x): the WIDEST real quick row is a person's L$1/10/50/100/500 (PayPrice.avatarPayButtons). At the
  -- pinned 300 px it computes to ~324 px of buttons + spacing against ~284 px of content (L$1 measured 48 px wide on
  -- BoxName), so L$500 would clip on 08ccabcd. Structural, like row 9: that row is all five, every one is ButtonWrap
  -- (the engine wraps a ButtonWrap that does not fit after a SameLine), SameLine only between them. NEGCTRL: the
  -- same person frame with 08ccabcd's emission put back fails. The rehearsal LOOK covers it when a person is in reach.
  let wrapIds cmds = [ bid | ButtonWrap bid _ <- inWin cmds, bid >= 17010, bid < 17015 ]
      widestWraps cmds = quick cmds == ["L$1", "L$10", "L$50", "L$100", "L$500"]
                         && length (wrapIds cmds) == 5 && rowOk cmds
      person08 = concatMap old08 personCmds
  gateAssert ("pay.widest-quick-row-person-1-10-50-100-500-all-wrap: " ++ show (quick personCmds, wrapIds personCmds))
    (widestWraps personCmds && widestWraps typedCmds)
  gateAssert ("pay.NEGCTRL-08ccabcd-person-row-fails-the-wrap-check: " ++ show (wrapIds person08, plainQuick person08))
    (not (widestWraps person08) && quick person08 == quick personCmds)
  openPayDialog gs payActions jar "Tip Jar" False
  _ <- drawPay
  nC0 <- paidCount
  payEvents [ButtonClicked 17001]
  nC1 <- paidCount
  cancelClosed <- isNothing <$> readIORef (gsPayDialog gs)
  gateAssert ("pay.cancel-while-waiting-closes-sends-nothing: " ++ show (cancelClosed, nC1 - nC0))
    (cancelClosed && nC1 == nC0)
  guiClosePayDialog gs
  setInputBuf 17050 ""
  putStrLn "PAY_WINDOW_GATE PASS typed-no-enter=sent+shown empty-box=nothing stale-label=nothing person=standard+no-request object=no-box-until-reply foreign-reply=ignored reply=buttons+default typed-kept-over-reply repeated-reply=ignored no-reply=one-reask+says-so pay-hide=no-box fits-content+cancel=8/8-states cancel-while-waiting=closes+nothing-sent pay-own-row+quick-wrap=8/8-states widest-row=person-5-wrap negctl=p1+p3+p6-fail-on-r1+row9+9b-fail-on-08ccabcd"

  -- Envy's r4 READ note (post-alpha, 11-11): /groupim takes the same exact-or-unique name as
  -- /leave. It used to open the FIRST group containing the text ("Gate Builders Club" for both
  -- "/groupim gate" and "/groupim gate builders").
  groupImRef <- newIORef ([] :: [(LLUUID, Int)])
  let groupImActions = chatActions { vaSendIM = \_ sess _ _ dialog -> modifyIORef' groupImRef ((sess, dialog) :) }
      typeGroupIm line = do
        setInputBuf 1001 line
        handleUIEvents gs groupImActions "Gate" "Resident" [TextChanged 1001]
  writeIORef (gsGroups gs) [grp "Gate Builders Club" 0x60, grp "Gate Builders" 0x70, grp "Gate Ravens" 0xB0]
  typeGroupIm "/groupim gate"
  manyIm <- readIORef groupImRef
  gateAssert ("groupim.many-matches-opens-none: " ++ show manyIm) (null manyIm)
  typeGroupIm "/groupim GATE BUILDERS"
  exactIm <- readIORef groupImRef
  gateAssert ("groupim.exact-name-wins: " ++ show exactIm) (exactIm == [(testUuid 0x70, 15)])
  typeGroupIm "/groupim raven"
  oneIm <- readIORef groupImRef
  gateAssert ("groupim.one-match-opens: " ++ show oneIm) (oneIm == [(testUuid 0xB0, 15), (testUuid 0x70, 15)])
  putStrLn "GROUPIM_GATE PASS many=none exact=wins one=opens dialog=15"

  -- A9 (post-alpha, 11-11; Envy's r3 READ follow-up 1): with more than 100 avatars around, the
  -- Nearby list kept only avatars whose index in gsNearby was below 100, so a NEAR avatar with a
  -- later index was left out. Now the first 100 sorted rows show, each row's buttons are numbered by
  -- display row, and a click maps the row back to its avatar.
  offerRef <- newIORef ([] :: [LLUUID])
  let crowd = NearbyAvatar "gate-me" "Gate Me" 128 128 24
        : [ NearbyAvatar (T.pack (uuidToString (testUuid (fromIntegral n)))) (T.pack ("Gate Crowd " ++ show n))
              (158 + fromIntegral n) 128 24
          | n <- [1 .. 149 :: Int] ]  -- real UUIDs (0x01..0x95, below nearOne's 0xC0): a wrong pick shows
      nearOne = NearbyAvatar (T.pack (uuidToString (testUuid 0xC0))) "Gate Near" 130 128 24
      tpActions = chatActions { vaOfferTeleport = \u _ -> modifyIORef' offerRef (u :) }
  writeIORef (gsNearby gs) (take 120 crowd ++ [nearOne] ++ drop 120 crowd)
  writeIORef (gsNearbyYouIdx gs) 0
  modifyIORef' (gsPanelOpen gs) (Map.insert "Nearby" True)
  nearbyUI <- renderAllPanels gs (landmarksGateContext inventory)
  let nearbyButtons = [bid | Button bid lbl <- nearbyUI, "TP##nb" `T.isPrefixOf` lbl]
  gateAssert ("nearby.near-avatar-listed-index-120: TP##nb120 on row 1")
    (Button 9801 "TP##nb120" `elem` nearbyUI)
  gateAssert ("nearby.rows-capped-at-100: " ++ show (length nearbyButtons) ++ " TP buttons, max "
              ++ show (maximum (0 : nearbyButtons)))
    (length nearbyButtons == 99 && maximum (0 : nearbyButtons) == 9899)
  handleUIEvents gs tpActions "Gate" "Resident" [ButtonClicked 9801]
  offered <- readIORef offerRef
  gateAssert ("nearby.row-click-maps-back: " ++ show offered) (offered == [testUuid 0xC0])
  -- The IM button reaches two dispatchers in one frame (UIEventDispatch: Panels.processUIEvents,
  -- then EventHandlers.handleUIEvents). The Panels arm used to open gsNearby !! row as well: a
  -- second conversation, with the wrong avatar. Drive both, in that order.
  writeIORef (gsIMSessions gs) Map.empty
  processUIEvents gs [ButtonClicked 9201]
  handleUIEvents gs chatActions "Gate" "Resident" [ButtonClicked 9201]
  imKeys <- Map.keys <$> readIORef (gsIMSessions gs)
  gateAssert ("nearby.im-click-opens-that-row-only: " ++ show (length imKeys) ++ " conversation(s)")
    (imKeys == [uuidBytes (testUuid 0xC0)])
  putStrLn "NEARBY_ROWS_GATE PASS near-index-120=row-1 rows=100(99-buttons+you) row-click=that-avatar im-click=that-row-only"

  -- "Reset to Defaults" in Preferences puts the water back to Standard as well (High used to stay on).
  waterGs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsWaterQuality waterGs) 2
  processUIEvents waterGs [ButtonClicked 19070]
  waterReset <- readIORef (gsWaterQuality waterGs)
  gateAssert ("preferences.reset-water-standard: " ++ show waterReset) (waterReset == 1)

  -- A7a (alpha 11-11): IM history keeps a message with a line break, a tab and a backslash whole,
  -- and the message after it. A file saved before the fix (no IMHIST line) still loads raw.
  let imMsg from txt = IMMessage { imFrom = from, imText = txt, imTime = "12:00", imIsMe = False }
      tricky = "line one\nline two\twith a tab, \\n not a break, C:\\new"
      histKey = uuidBytes (testUuid 0x80)
      histSess = (session "Gate Pen") { isMessages = Seq.fromList [imMsg "Gate Pen" tricky, imMsg "You" "after it"] }
      textsOf key m = maybe [] (map imText . toList . isMessages) (Map.lookup key m)
  saveIMHistory (Map.singleton histKey histSess) "im_history_gate.txt"
  loaded <- loadIMHistory "im_history_gate.txt"
  let texts = textsOf histKey loaded
  gateAssert ("im.history.line-break-round-trip: " ++ show texts) (texts == [tricky, "after it"])
  writeFile "im_history_old.txt" $
    "SESSION\t909192939495969798999a9b9c9d9e9f\tGate Old\t0\t0\nMSG\tGate Old\tC:\\new\\temp\t12:00\t0\n"
  old <- loadIMHistory "im_history_old.txt"
  let oldTexts = textsOf (uuidBytes (testUuid 0x90)) old
  gateAssert ("im.history.old-file-loads-raw: " ++ show oldTexts) (oldTexts == ["C:\\new\\temp"])
  putStrLn "IM_HISTORY_GATE PASS break+tab+backslash=round-trip next-message=kept old-file=raw"

  -- Envy r3 READ follow-up 2 (post-alpha, 11-11): a sit flip whose seat parent does not resolve
  -- retried the resolve on EVERY frame (the old code: 3600 tries over these 3600 frames). Now the
  -- first try is at once, then 15 frames doubling to 900, kept per seat parent.
  let pollRun :: Maybe Word32 -> (Int -> Bool) -> [Int] -> ParcelPollState Word32
              -> ([(Int, PollWhy)], ParcelPollState Word32)
      pollRun pollParent resolves pollFrames st0 = foldl pollStep ([], st0) pollFrames
        where
          pollStep (acc, st) fr = case parcelPollDue fr pollParent st of
            Nothing  -> (acc, st)
            Just why -> (acc ++ [(fr, why)], parcelPollAfter fr pollParent (resolves fr) st)
      sentStanding = parcelPollAfter 30 (Just 0) True initialParcelPoll
      sentSeated = parcelPollAfter 30 (Just 77) True initialParcelPoll
      (stuckTries, stuckSt) = pollRun (Just 77) (const False) [31 .. 3630] sentStanding
      stuckFlips = [fr | (fr, PollFlip) <- stuckTries]
  gateAssert ("parcel.poll.first-try-at-once: " ++ show (take 3 stuckTries)) (take 1 stuckFlips == [31])
  gateAssert ("parcel.poll.backs-off: " ++ show (length stuckTries) ++ " tries " ++ show stuckTries)
    (length stuckTries <= 12)
  let (otherSeat, _) = pollRun (Just 88) (const False) [3631] stuckSt
  gateAssert ("parcel.poll.new-seat-at-once: " ++ show otherSeat) (otherSeat == [(3631, PollFlip)])
  let (resolved, resolvedSt) = pollRun (Just 77) (>= 4000) [3631 .. 4600] stuckSt
  gateAssert ("parcel.poll.resolves-on-next-try: " ++ show (resolved, resolvedSt))
    (resolved == [(4500, PollFlip)] && ppSentSeat resolvedSt == Just True && ppWaitFor resolvedSt == Nothing)
  let (stoodUp, stoodSt) = pollRun (Just 0) (const True) [31, 32] sentSeated
  gateAssert ("parcel.poll.stand-at-once: " ++ show stoodUp)
    (stoodUp == [(31, PollFlip)] && ppSentSeat stoodSt == Just False)
  putStrLn $ "PARCEL_POLL_GATE PASS stuck-seat=" ++ show (length stuckTries)
    ++ "-tries/3600-frames(old=3600) first=f31 new-seat=at-once resolve=f4500 stand=at-once"
  mfaGateRows

-- Two-step sign-in (Envy READ of the MFA design, 11-11; lane-MFA design
-- LocalDir/mfa/MFA_DESIGN_2026-11-12.md).  The generic rows drive the
-- real functions with two obviously fake names; the production names are
-- checked against the public docs' `token` / `mfa_hash` on their own row.
mfaGateRows :: IO ()
mfaGateRows = do
  let fakeNames = MfaWireNames "gate-code-name" "gate-trusted-name"
      unknownNames = MfaWireNames mfaUnknownName mfaUnknownName
      secret raw = maybe (error ("mfa gate fixture: " ++ raw)) id (mfaSecret raw)
      code = secret "123456"
      trusted = secret "trusted-fixture"
      mfaCreds c t = LoginCredentials
        { lcFirstName = "Gate", lcLastName = "Resident", lcPassword = "x"
        , lcStart = "last", lcLoginURI = "https://login.invalid.example/"
        , lcChannel = "mfa-gate", lcVersion = "0", lcConsents = []
        , lcMfaCode = c, lcMfaTrusted = t }
      machine = fallbackMachineIdentity "mfa-gate"
      keysOf value = case value of
        RpcStruct members -> Map.keys members
        _ -> []
      member names c t key = lookupStruct key (buildLoginParamsWith names machine (mfaCreds c t)) >>= rpcString
      -- The request with no MFA member at all (names UNKNOWN never go out).
      coreKeys = keysOf (buildLoginParamsWith unknownNames machine (mfaCreds Nothing Nothing))
  -- MFA_PARAMS: code / saved value sent; absent -> sent as ""; names UNKNOWN -> never sent.
  gateAssert "mfa.params.code-sent" (member fakeNames (Just code) Nothing "gate-code-name" == Just "123456")
  gateAssert "mfa.params.trusted-sent" (member fakeNames Nothing (Just trusted) "gate-trusted-name" == Just "trusted-fixture")
  gateAssert "mfa.params.absent-sent-empty"
    (member fakeNames Nothing Nothing "gate-code-name" == Just ""
      && member fakeNames Nothing Nothing "gate-trusted-name" == Just ""
      && member fakeNames (Just code) Nothing "gate-trusted-name" == Just ""
      && member fakeNames Nothing (Just trusted) "gate-code-name" == Just "")
  gateAssert ("mfa.params.unknown-never-sent: " ++ show (keysOf (buildLoginParamsWith unknownNames machine (mfaCreds (Just code) (Just trusted)))))
    (keysOf (buildLoginParamsWith unknownNames machine (mfaCreds (Just code) (Just trusted))) == coreKeys)
  -- Production: the public docs' names, both on a plain login, both "".
  gateAssert ("mfa.params.production-names: " ++ show mfaWireNames)
    (mfaWireNames == MfaWireNames "token" "mfa_hash"
      && keysOf (buildLoginParams machine (mfaCreds Nothing Nothing)) == sort (coreKeys ++ ["mfa_hash", "token"])
      && member mfaWireNames Nothing Nothing "token" == Just ""
      && member mfaWireNames Nothing Nothing "mfa_hash" == Just ""
      && member mfaWireNames (Just code) (Just trusted) "token" == Just "123456"
      && member mfaWireNames (Just code) (Just trusted) "mfa_hash" == Just "trusted-fixture")
  gateAssert "mfa.params.core-wins-a-clash"
    ((lookupStruct "first" (buildLoginParamsWith (MfaWireNames "first" "passwd") machine (mfaCreds (Just code) (Just trusted))) >>= rpcString) == Just "Gate")
  gateAssert "mfa.params.reply-read-when-known"
    (mfaTrustedFromReply fakeNames (RpcStruct (Map.fromList [("gate-trusted-name", RpcString "t-1")])) == mfaSecret "t-1"
      && mfaTrustedFromReply unknownNames (RpcStruct (Map.fromList [(mfaUnknownName, RpcString "t-1")])) == Nothing)
  gateAssert "mfa.params.banner-no-chooser"
    (renderLoginFailure (LoginMfaRequired "") == "This account needs a sign-in code from its authenticator app; log in from OpenGirl's login screen to enter it.")
  gateAssert "mfa.params.redacted-in-show"
    (not (any (`isInfixOf` show (mfaCreds (Just code) (Just trusted))) ["123456", "trusted-fixture"]))
  -- MFA_PROMPT: which refusals open the code screen.
  gateAssert "mfa.prompt.challenge" (loginMfaPrompt (mfaCreds Nothing Nothing) (LoginMfaRequired "Enter a code.") == Just "Enter a code.")
  gateAssert "mfa.prompt.wrong-code" (loginMfaPrompt (mfaCreds (Just code) Nothing) (LoginDenied "key" "Sorry!") == Just "Sorry!")
  gateAssert "mfa.prompt.wrong-password-no-code" (isNothing (loginMfaPrompt (mfaCreds Nothing (Just trusted)) (LoginDenied "key" "Sorry!")))
  gateAssert "mfa.prompt.consent-is-not-mfa" (isNothing (loginMfaPrompt (mfaCreds (Just code) Nothing) (LoginTosRequired "ToS")))
  gateAssert "mfa.prompt.other-refusal-with-code"
    (isNothing (loginMfaPrompt (mfaCreds (Just code) Nothing) (LoginDenied "presence" "Already logged in.")))
  gateAssert "mfa.prompt.http-error-with-code"
    (isNothing (loginMfaPrompt (mfaCreds (Just code) Nothing) (LoginHttpError "HTTP 500: Internal Server Error")))
  -- MFA_RETRY: a re-login after an XMLRPC success never resends the spent code.
  let earnedReply = RpcStruct (Map.fromList [("login", RpcString "true"), ("mfa_hash", RpcString "earned-fixture")])
      bareReply = RpcStruct (Map.fromList [("login", RpcString "true")])
      (retry1, carried1) = loginRetryCredentials (mfaCreds (Just code) Nothing) Nothing earnedReply
      (retry2, carried2) = loginRetryCredentials retry1 carried1 bareReply
      afterNone = loginCredentialsAfterSuccess (mfaCreds (Just code) (Just trusted)) Nothing
  gateAssert "mfa.retry.drops-spent-code-carries-earned"
    (isNothing (lcMfaCode retry1) && lcMfaTrusted retry1 == mfaSecret "earned-fixture" && carried1 == mfaSecret "earned-fixture")
  gateAssert "mfa.retry.carry-survives-a-reply-without-one"
    (isNothing (lcMfaCode retry2) && lcMfaTrusted retry2 == mfaSecret "earned-fixture" && carried2 == mfaSecret "earned-fixture")
  gateAssert "mfa.retry.none-earned-keeps-saved"
    (isNothing (lcMfaCode afterNone) && lcMfaTrusted afterNone == Just trusted)
  putStrLn $ "MFA_PARAMS_GATE PASS names=token/mfa_hash absent=sent-empty unknown=never-sent core=wins reply=read-when-known show=redacted"
    ++ " prompt=challenge+wrong-code other-refusal=no http-error=no retry=no-spent-code+carries-earned screen="
    ++ (if mfaCodeScreenAvailable mfaWireNames then "on" else "OFF")

  -- MFA_CODE_CHECK: the local check, before anything is sent.
  let digits = fmap mfaSecretString . either (const Nothing) Just . normaliseMfaCode
  gateAssert "mfa.code.spaced-ok" (digits "123 456" == Just "123456" && digits " 123456 " == Just "123456")
  gateAssert "mfa.code.refused"
    (all ((== Left mfaCodeRefusal) . normaliseMfaCode) ["12345", "12a456", "1234567", "", "\65297\65298\65299\65300\65301\65302"])
  let codeModel = withLoginMfa (MfaPrompt "Enter your code." (RejectedProfile "fixture") [ConsentTermsOfService] Nothing)
        (initialLoginMenuModel 1920 1080 0 (Right emptyProfileStore) (Left (CredentialLegacyNotFound [])) [])
      codeIds = loginMenuWidgetIds (renderLoginMenu codeModel)
  gateAssert ("mfa.code.screen-has-box-and-buttons: " ++ show codeIds)
    (all (`elem` codeIds) [loginMenuMfaCodeInputId, loginMfaLoginButtonId, loginMfaCancelButtonId])
  gateAssert "mfa.code.modal"
    (loginMenuActionForEvent codeModel (ButtonClicked loginMfaLoginButtonId) == Just SubmitMfaCode
      && loginMenuActionForEvent codeModel (TextChanged loginMenuMfaCodeInputId) == Just SubmitMfaCode
      && loginMenuActionForEvent codeModel (ButtonClicked loginMfaCancelButtonId) == Just CancelMfaCode
      && loginMenuActionForEvent codeModel (ButtonClicked loginConsentAgreeButtonId) == Nothing)
  gateAssert "mfa.code.retry-keeps-consents"
    (maybe False ((== [ConsentTermsOfService]) . mfaRetryGrants) (lmMfa codeModel))
  gateAssert "mfa.code.cancel-sends-nothing" (isNothing (lmMfa (cancelLoginMfa codeModel)))
  putStrLn "MFA_CODE_CHECK_GATE PASS \"123 456\"=ok 12345/12a456/1234567/empty/fullwidth=refused screen=box+login+cancel modal=yes"

  -- MFA_NOTE: an mfa note reopens the code screen (today: a plain banner).
  let notePath = "mfa_gate_note.txt"
  writeLoginMfaNote notePath (RejectedProfile "fixture") "Enter the code from your app."
  mfaNote <- takeLoginFailureNote notePath
  gateAssert ("mfa.note.marked: " ++ show mfaNote)
    (fmap lfnMfa mfaNote == Just True && (lfnConsent =<< mfaNote) == Nothing
      && fmap lfnMessage mfaNote == Just "Enter the code from your app."
      && fmap lfnSource mfaNote == Just (RejectedProfile "fixture"))
  writeLoginMfaNote notePath RejectedLegacy ""
  emptyNote <- takeLoginFailureNote notePath
  gateAssert ("mfa.note.opens-without-grid-words: " ++ show emptyNote) (fmap lfnMfa emptyNote == Just True)
  writeLoginFailureNote notePath RejectedLegacy "Wrong password."
  plainNote <- takeLoginFailureNote notePath
  gateAssert "mfa.note.plain-stays-plain" (fmap lfnMfa plainNote == Just False)
  putStrLn "MFA_NOTE_GATE PASS mfa-note=code-screen empty-text=code-screen plain=banner"

  -- MFA_REMEMBER: the reply's value lands on the profile, survives the store, stays redacted.
  let fixture = LoginProfile "fixture" "Fixture Resident" "Fixture" "Resident" "fixture-secret" Nothing
      store0 = LoginProfileStore loginProfileSchema Nothing [fixture]
      -- A Nothing here leaves store0, which then fails both checks below.
      store1 = maybe store0 id (withProfileMfaTrusted "fixture" (Just "trusted-fixture") store0)
  gateAssert "mfa.remember.missing-profile" (isNothing (withProfileMfaTrusted "gone" (Just "x") store0))
  let storeDir = "mfa_gate_login_profiles"
      storePath = storeDir </> "creds.txt"
  _ <- writeProfileStore storePath store0
  bytesWithout <- BS.readFile storePath
  saved <- setProfileMfaTrusted storePath "fixture" trusted
  bytesWith <- BS.readFile storePath
  -- No key at all when there is none; the sealed key (never the plaintext
  -- one, never the value) once there is.
  gateAssert "mfa.remember.shape-without"
    (not ("mfa_trusted" `BS.isInfixOf` bytesWithout)
      && "mfa_trusted_dpapi" `BS.isInfixOf` bytesWith
      && not ("\"mfa_trusted\"" `BS.isInfixOf` bytesWith)
      && not ("trusted-fixture" `BS.isInfixOf` bytesWith))
  savedAgain <- setProfileMfaTrusted storePath "fixture" trusted
  bytesAgain <- BS.readFile storePath
  gateAssert "mfa.remember.same-value-no-rewrite" (savedAgain == Right () && bytesAgain == bytesWith)
  reloaded <- loadProfileStore storePath
  revealed <- either (const (pure Nothing)) revealProfileStore reloaded
  gateAssert ("mfa.remember.round-trip: " ++ show (saved, reloaded))
    (saved == Right () && revealed == Just store1)
  gateAssert "mfa.remember.edit-keeps"
    (fmap (lpMfaTrusted . fst) (upsertAccountProfile (Just "fixture") "Fixture Resident" "new-password" store1)
      == Right (Just "trusted-fixture"))
  gateAssert "mfa.remember.redacted-in-show"
    (not ("trusted-fixture" `isInfixOf` (show store1 ++ show (lpsProfiles store1))))
  Dir.removeDirectoryRecursive storeDir
  putStrLn "MFA_REMEMBER_GATE PASS lands-on-profile=yes round-trip=yes shape-without=yes sealed-on-disk=yes same-value=no-rewrite edit=keeps show=redacted"

  -- MFA_ONESHOT: the code file is deleted on read; a 121-s-old one is ignored.
  let codeDir = "mfa_gate_code"
      codePath = codeDir </> "mfa_code.txt"
      owner = "profile:fixture" :: Text
  handed <- writeMfaCodeFile codePath owner code
  firstTake <- takeMfaCodeFile codePath owner
  stillThere <- Dir.doesFileExist codePath
  secondTake <- takeMfaCodeFile codePath owner
  gateAssert ("mfa.oneshot.read-once: " ++ show (handed, firstTake, stillThere, secondTake))
    (handed == Right () && firstTake == Just code && not stillThere && isNothing secondTake)
  _ <- writeMfaCodeFile codePath owner code
  now <- Clock.getCurrentTime
  Dir.setModificationTime codePath (Clock.addUTCTime (-121) now)
  oldTake <- takeMfaCodeFile codePath owner
  oldThere <- Dir.doesFileExist codePath
  gateAssert ("mfa.oneshot.stale-ignored: " ++ show (oldTake, oldThere)) (isNothing oldTake && not oldThere)
  gateAssert "mfa.oneshot.fresh-window"
    (mfaCodeFresh now (Clock.addUTCTime (-120) now) && not (mfaCodeFresh now (Clock.addUTCTime (-121) now)))
  _ <- writeMfaCodeFile codePath owner code
  otherTake <- takeMfaCodeFile codePath "profile:other"
  otherThere <- Dir.doesFileExist codePath
  gateAssert ("mfa.oneshot.other-account-refused: " ++ show (otherTake, otherThere))
    (isNothing otherTake && not otherThere)
  gateAssert "mfa.oneshot.owner-names-match"
    (originMfaCodeOwner (OriginProfile "fixture") == rejectedMfaCodeOwner (RejectedProfile "fixture")
      && originMfaCodeOwner (OriginLegacy "creds.txt") == rejectedMfaCodeOwner RejectedLegacy
      && isJust (rejectedMfaCodeOwner RejectedLegacy)
      && isNothing (rejectedMfaCodeOwner RejectedOtherSource)
      && isNothing (originMfaCodeOwner (OriginExplicitFile "explicit.txt")))
  Dir.removeDirectoryRecursive codeDir
  putStrLn "MFA_ONESHOT_GATE PASS read=deleted second-read=none 121s-old=ignored+deleted other-account=ignored+deleted other-source=no-file"

-- [DAMAGED-CACHE] (lane-HUNTC 2026-12-22): a cached texture file that lost its end in a power cut, or that doesn't
-- decode, is fetched from the server again.  Before, it was used as it was, in this session and in every later one: the
-- texture stayed missing.  The rows drive the real fetches and the real decode-failure path against a server on this PC
-- that counts the requests.  Every row is printed; the gate fails at the end.
damagedCacheGateRows :: FilePath -> IO ()
damagedCacheGateRows root = withFreshDirectory "damaged-cache" $ \_ -> withoutDiskReserve $ do
  badRef <- newIORef ([] :: [String])
  throttle <- newHttpThrottle
  tc <- TexC.newTextureCache throttle
  let row name ok detail = do
        putStrLn ("DAMAGED_CACHE " ++ (if ok then "ok   " else "FAIL ") ++ name ++ " (" ++ detail ++ ")")
        unless ok (modifyIORef' badRef (name :))
      served  = BS.pack (take 4096 (cycle [1 .. 251]))
      healthy = BS.reverse served
      cutOff  = BS.take 1000 served <> BS.replicate 3096 0
      garbled = BS.replicate 4096 0x5A
      padded  = BS.take 200 served <> BS.pack [0xFF, 0xD9] <> BS.replicate 440 0
      named bytes
        | bytes == served  = "the server's"
        | bytes == healthy = "the healthy file's"
        | bytes == cutOff  = "the cut file's"
        | bytes == garbled = "the garbled file's"
        | bytes == padded  = "the filled up file's"
        | otherwise        = show (BS.length bytes) ++ " other bytes"
      put u = BS.writeFile (TexC.texDiskCachePath tc u)
      onDisk u = do
        there <- doesFileExist (TexC.texDiskCachePath tc u)
        if there then named <$> BS.readFile (TexC.texDiskCachePath tc u) else pure "no file"
      shown :: Either SomeException BS.ByteString -> String
      shown = either (("failed: " ++) . take 60 . show) named
      uHealthy = testUuid 0x01
      uCut     = testUuid 0x21
      uGarbled = testUuid 0x41
      uBaked   = testUuid 0x61
      uPadded  = testUuid 0x81
  withCountingHTTPServer served $ \base asked -> do
    let fetch u = do
          got <- shown <$> try (TexC.fetchJ2CData tc base u)
          n <- asked
          pure (got, n)
        same name want got = row name (got == want) (show got)
        -- The delete runs on its own thread: wait until the file is gone, at most 5 seconds.
        gone u = do
          let wait n = do
                there <- doesFileExist (TexC.texDiskCachePath tc u)
                when (there && n > (0 :: Int)) (threadDelay 20000 >> wait (n - 1))
          wait 250
          onDisk u
    put uHealthy healthy
    fetch uHealthy >>= same "a healthy file is used, nothing is fetched" ("the healthy file's", 0)
    put uPadded padded
    fetch uPadded >>= same "a tiny texture filled up with zeros behind its end mark is used" ("the filled up file's", 0)
    put uCut cutOff
    fetch uCut >>= same "a file whose end is zeros is fetched again" ("the server's", 1)
    onDisk uCut >>= same "and what was fetched is in the cache now" "the server's"
    fetch uCut >>= same "so the next fetch reads the cache" ("the server's", 1)
    put uGarbled garbled
    fetch uGarbled >>= same "(a file that only doesn't decode is used)" ("the garbled file's", 1)
    TexC.noteDecodeFailure tc uGarbled (BS.length garbled)
    gone uGarbled >>= same "its first decode failure deletes it" "no file"
    fetch uGarbled >>= same "and the next fetch asks the server" ("the server's", 2)
    TexC.noteDecodeFailure tc uGarbled (BS.length served)
    threadDelay 500000   -- time for a delete that must not come
    onDisk uGarbled >>= same "broken on the server too: the second failure keeps the file" "the server's"
    fetch uGarbled >>= same "so it is not fetched over and over" ("the server's", 2)
    put uBaked cutOff
    baked <- shown <$> try (TexC.fetchFromUrl tc uBaked (base ++ "/baked"))
    nBaked <- asked
    same "an avatar's baked texture whose end is zeros is fetched again" ("the server's", 3) (baked, nBaked)
  -- The mesh loader needs the engine; mesh-hit-selftest tests its delete. These two rows read the source: both places where
  -- a mesh's bytes turn out to be bad still call it, because without the calls everything else stays green.
  meshSrc <- lines . BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "MeshCache.hs")
  let meshCode = [dropWhile isSpace l | l <- meshSrc, not ("--" `isPrefixOf` dropWhile isSpace l)]
      wired name line = row name (length (filter (line `isPrefixOf`) meshCode) == 1) "one line in MeshCache.hs"
  wired "a mesh that Haskell can't decode loses its file" "dropUndecodable (diskCachePath mc k)"
  wired "a mesh that the engine can't decode loses its file"
    "when (meshDecodeReasonIsBadBytes reason) $ dropUndecodable (diskCachePath mc k)"
  bad <- readIORef badRef
  gateAssert ("damaged_cache.rows: " ++ show (reverse bad)) (null bad)
  putStrLn "DAMAGED_CACHE_GATE PASS zero-end=fetched-again undecodable=deleted-once healthy=used baked=fetched-again"

-- A nearly full disk pauses the cache's writes; on a test PC that would fail the rows above for the wrong reason.
withoutDiskReserve :: IO a -> IO a
withoutDiskReserve action =
  bracket (lookupEnv name <* setEnv name "0") (maybe (unsetEnv name) (setEnv name)) (const action)
  where name = "OPENGIRL_CACHE_RESERVE_GB"

-- A web server on this PC that sends the same body to every request and counts the requests.  It is stopped by a last
-- connection, not by killThread: the gate runs without -threaded, where accept doesn't let go.
withCountingHTTPServer :: BS.ByteString -> (String -> IO Int -> IO a) -> IO a
withCountingHTTPServer body action =
  bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \listener -> do
    Socket.bind listener (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen listener 8
    address <- Socket.getSocketName listener
    port <- case address of
      Socket.SockAddrInet value _ -> pure value
      _ -> throwIO (GateFailure "loopback server did not bind IPv4")
    askedRef <- newIORef (0 :: Int)
    stopRef <- newIORef False
    done <- newEmptyMVar
    let header = BSC.pack ("HTTP/1.1 200 OK\r\nContent-Type: image/x-j2c\r\nContent-Length: "
                            ++ show (BS.length body) ++ "\r\nConnection: close\r\n\r\n")
        answer connection = do
          _ <- receiveHTTPRequest connection
          modifyIORef' askedRef (+ 1)
          SocketBS.sendAll connection (header <> body)
        serve = do
          (connection, _) <- Socket.accept listener
          stop <- readIORef stopRef
          unless stop $ do
            result <- try (answer connection) :: IO (Either SomeException ())
            either (putStrLn . ("loopback server: " ++) . show) pure result
          Socket.close connection
          if stop then putMVar done () else serve
        finish = do
          writeIORef stopRef True
          bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close
            (`Socket.connect` address)
          takeMVar done
    _ <- forkIO serve
    action ("http://127.0.0.1:" ++ show port) (readIORef askedRef) `finally` finish

-- | [BUSY-START] Busy mode is off after every start, whatever the file of the last session says; its text is kept.
busyStartRows :: IO ()
busyStartRows = do
  let start file = do
        gs <- newGUIStateWith PanelSpec.defaultPanelState
        loadPreferences gs file
        (,) <$> readIORef (gsBusyMode gs) <*> (T.unpack <$> readIORef (gsBusyMessage gs))
  writeFile "busy_old.txt" "ShowTimestamps=True\nBusyMode=True\nBusyMessage=At dinner\nToastDuration=5.0\n"
  old <- start "busy_old.txt"
  away <- newGUIStateWith PanelSpec.defaultPanelState
  guiSetBusyMode away True
  writeIORef (gsBusyMessage away) (T.pack "Back at nine")
  savePreferences away "busy_saved.txt"
  stillBusy <- readIORef (gsBusyMode away)
  new <- start "busy_saved.txt"
  let wrong = [ row | (row, ok) <-
        [ ("a file of 0.7.3 that says BusyMode=True: off", not (fst old)), ("its text is kept", snd old == "At dinner")
        , ("busy, saved, started again: off", not (fst new)), ("the new text is kept", snd new == "Back at nine")
        , ("saving does not end busy mode", stillBusy) ], not ok ]
  gateAssert ("busy mode after a start: " ++ show wrong) (null wrong)

-- The switch itself is tested with real connections in test/MusicSwitch.  These rows read the source: each place that has
-- to ask the switch still does, because without its line everything else stays green.
musicWiringRows :: FilePath -> IO ()
musicWiringRows root = forM_
  [ ("a parcel answer", ["CallbackWiring.hs"], "mapM_ (applyMusic guiState True) mAudioWorker")
  , ("a click", ["Frame", "UIEventDispatch.hs"], "mapM_ (musicEvent guiState mAudioWorker) uiEvents")
  , ("once a second", ["Frame", "UIEventDispatch.hs"], "applyMusic guiState False worker")
  , ("a teleport forgets the old land's address", ["TeleportHandler.hs"]
    , "writeIORef (gsParcelMusicURL (tcGuiState ctx)) \"\"")
  , ("the On Air window's numbers", ["GUI", "DJStats.hs"], "curUrl  <- statsAddress gs")
  , ("the On Air window's request", ["GUI", "DJStats.hs"], "urlT <- statsAddress gs")
  , ("a neighbour's answer is not the own land's", ["EventQueue.hs"], "if replyIsOwnLand body")
  ] $ \(label, file, line) -> do
    src <- BSC.unpack <$> BS.readFile (foldl (</>) (root </> "src" </> "Viewer") file)
    let code = [l | l <- lines src, not ("--" `isPrefixOf` dropWhile isSpace l)]
    gateAssert ("music wiring: " ++ label) (any (line `isInfixOf`) code)

testUuid :: Word8 -> LLUUID
testUuid start = LLUUID $ BS.pack [start .. start + 15]

rawUuid :: LLUUID -> [Word8]
rawUuid = BS.unpack . uuidBytes

packTestU32BE :: Word32 -> [Word8]
packTestU32BE value =
  [ fromIntegral (value `shiftR` 24)
  , fromIntegral (value `shiftR` 16)
  , fromIntegral (value `shiftR` 8)
  , fromIntegral value
  ]

synthImprovedIM :: Word32 -> LLUUID -> LLUUID -> LLUUID -> LLUUID
                  -> String -> String -> Word8 -> BS.ByteString
synthImprovedIM seqNum sender senderSession recipient lureId fromName message dialog =
  setZeroCodingFlag $ zeroCodeEncode $ BS.pack $ concat
    [ [0x40], packTestU32BE seqNum, [0]
    , [0xFF, 0xFF, 0x00, 0xFE]
    , rawUuid sender, rawUuid senderSession
    , [0]
    , rawUuid recipient
    , replicate 4 0
    , replicate 16 0
    , replicate 12 0
    , [0, dialog]
    , rawUuid lureId
    , replicate 4 0
    , [fromIntegral (length nameBytes)], nameBytes
    , [ fromIntegral (length messageBytes)
      , fromIntegral (length messageBytes `shiftR` 8)
      ]
    , messageBytes
    , [0, 0]
    ]
  where
    nameBytes = BS.unpack (TE.encodeUtf8 (T.pack fromName)) ++ [0]
    messageBytes = BS.unpack (TE.encodeUtf8 (T.pack message)) ++ [0]

launchManifestSuite :: IO ()
launchManifestSuite = do
  let inputRows =
        [ ("OPENGIRL_ELLIE_PROVIDER_TOKEN", "oauth-sentinel-must-not-leak")
        , ("OPENGIRL_OPENAI_API_KEY", "api-key-sentinel-must-not-leak")
        , ("OPENGIRL_mixed_Key_name", "mixed-key-sentinel-must-not-leak")
        , ("OPENGIRL_DRAW_DIST", "512")
        ]
      redactedRows = map redactLaunchManifestEnv inputRows
      rendered = unlines [name ++ "=" ++ value | (name, value) <- redactedRows]
  gateAssert "TOKEN manifest value was not redacted"
    (lookup "OPENGIRL_ELLIE_PROVIDER_TOKEN" redactedRows == Just "<redacted>")
  gateAssert "KEY manifest value was not redacted"
    (lookup "OPENGIRL_OPENAI_API_KEY" redactedRows == Just "<redacted>")
  gateAssert "mixed-case KEY manifest value was not redacted"
    (lookup "OPENGIRL_mixed_Key_name" redactedRows == Just "<redacted>")
  gateAssert "non-secret manifest value drifted"
    (lookup "OPENGIRL_DRAW_DIST" redactedRows == Just "512")
  gateAssert "secret control literal reached rendered manifest"
    (not ("sentinel-must-not-leak" `isInfixOf` rendered))
  putStrLn "LAUNCH_MANIFEST_REDACTION token=PASS key=PASS mixed_case=PASS nonsecret=PRESERVED"

-- | PRIVACY MASK GATE (lane-HPSCENE 2026-12-15, Envy ruling after the real-log gate found
-- other avatars' key digits in a user-flavour log). The plain log is what a person attaches
-- to a public bug report: no line may carry another resident's key, whole or as its first
-- 8 hex digits. Three parts: (1) the pure printers, over a set of keys, read by
-- logLineHasKey; (2) NEGCTL: the OLD printers (first 8 hex digits, whole owner key) must
-- trip the same reader, else the reader is blind; (3) the print sites in the sources still
-- call the mask (a source read: the [UNDRAWN] row, the oracle rows and the engine's
-- [ALPHAHIDE] row are built inside IO / C++, so their text is checked where it is written).
privacyMaskSuite :: FilePath -> IO ()
privacyMaskSuite root = do
  let keys :: [String]
      keys = [ "572b154c-3c46-4b01-9a5e-0123456789ab", "36BE2729-AAAA-4BBB-8CCC-DDDDEEEEFFFF"
             , "603d75ec-0000-4000-8000-000000000001", "68b88371-ffff-4fff-bfff-fffffffffffe"
             , "15387ae4-a6b3-a0dc-2166-9e5e9066a541" ]
      leaks :: String -> [String]
      leaks line = [ k | k <- keys, logLineHasKey k line ]
      -- (1) the printers as shipped
      undrawnNew k = "[UNDRAWN] f=289 av=" ++ maskAvatarId k ++ " lid=783449281 par=8252"
      animNew = animStateKeysLine keys
      parcelOf o g = parcelGeneralUnknown { pgOwner = uuidFromString o, pgGroup = uuidFromString g }
      parcelNew = generalSummary (parcelOf (keys !! 0) (keys !! 4))
      -- (2) the printers as they were before this gate
      undrawnOld k = "[UNDRAWN] f=289 av=" ++ take 8 k ++ " lid=783449281 par=8252"
      animOld = "[ANIM-DIAG] animState keys=" ++ show (map (take 8) keys)
      parcelOld = "owner=" ++ (keys !! 0) ++ " groupOwned=False group=" ++ (keys !! 4)
  gateAssert "privmask: a parcel test key did not parse"
    (all (\k -> fmap uuidToString (uuidFromString k) == Just k) [keys !! 0, keys !! 4])
  gateAssert "privmask: [UNDRAWN] av= carries key digits" (all (null . leaks . undrawnNew) keys)
  gateAssert "privmask: [ANIM-DIAG] animState keys carries key digits" (null (leaks animNew))
  gateAssert "privmask: ParcelProperties owner= / group= carries key digits" (null (leaks parcelNew))
  gateAssert "privmask: owner is not printed as av#xxxx" (("owner=" ++ maskAvatarId (uuidStr (keys !! 0))) `isInfixOf` parcelNew)
  gateAssert "privmask: group is not printed as grp#xxxx" (("group=" ++ maskGroupId (uuidStr (keys !! 4))) `isInfixOf` parcelNew)
  gateAssert "privmask: one avatar must keep one tag (upper / lower case key)"
    (maskAvatarId "36BE2729-AAAA-4BBB-8CCC-DDDDEEEEFFFF" == maskAvatarId "36be2729-aaaa-4bbb-8ccc-ddddeeeeffff")
  gateAssert "privmask: the key list lost a row" (length (filter (== '#') animNew) == length keys)
  -- NEGCTL: the reader must see every old shape
  gateAssert "privmask NEGCTL: old [UNDRAWN] av=<8 hex> not seen" (all (\k -> leaks (undrawnOld k) == [k]) keys)
  gateAssert "privmask NEGCTL: old animState key list not seen" (length (leaks animOld) == length keys)
  gateAssert "privmask NEGCTL: old whole owner / group key not seen" (length (leaks parcelOld) == 2)
  gateAssert "privmask NEGCTL: upper-case key digits not seen" (logLineHasKey (keys !! 1) "x av=36be2729 y")
  -- [STORE-ORPHAN] rows: the orphan key (it may be an avatar: the row cannot tell)
  let orphanNew k = "[STORE-ORPHAN] f=10189 total=1 rows=[714523384:par=714523385" ++ storeOrphanUuidField (Just k) ++ ":pc=47:st=0:mesh=none]"
      orphanOld k = "[STORE-ORPHAN] f=10189 total=1 rows=[714523384:par=714523385:uuid=" ++ k ++ ":pc=47:st=0:mesh=none]"
  gateAssert "privmask: [STORE-ORPHAN] uuid= carries key digits" (all (null . leaks . orphanNew) keys)
  gateAssert "privmask: [STORE-ORPHAN] unparsed key is not printed as invalid" (storeOrphanUuidField Nothing == ":uuid=invalid")
  gateAssert "privmask NEGCTL: old [STORE-ORPHAN] whole key not seen" (all (\k -> leaks (orphanOld k) == [k]) keys)
  -- (3) the print sites
  app <- BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  udp <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "UdpCircuit.hs")
  eng <- BSC.unpack <$> BS.readFile (root </> "engine" </> "draw_builder.cpp")
  let appLines = lines app
      after :: String -> Int -> String
      after tag n = concat (take n (dropWhile (not . (tag `isInfixOf`)) appLines))
      siteOk :: String -> Bool
      siteOk txt = "maskAvatarId" `isInfixOf` txt && not ("take 8" `isInfixOf` txt)
      undrawnSite = after "\"[UNDRAWN] f=\"" 2
      petSite = after "\"[ANIMUNIT-ORACLE] PET o=\"" 1
      mismSite = after "[ANIMUNIT-ORACLE] FIRST-MISMATCH avatar=" 2
      inviteSite = concat (take 2 (dropWhile (not . ("Sent InviteGroupRequest" `isInfixOf`)) (lines udp)))
      alphaSite = concat (take 16 (dropWhile (not . ("std::snprintf(avu, sizeof(avu)" `isInfixOf`)) (lines eng)))
  gateAssert "privmask site: [UNDRAWN] av= is not masked in app/OpenGirl.hs" (siteOk undrawnSite)
  gateAssert "privmask site: [ANIM-DIAG] animState keys does not use animStateKeysLine"
    (any (\l -> "putStrLn" `isInfixOf` l && "animStateKeysLine" `isInfixOf` l) appLines
       && not (any ("\"[ANIM-DIAG] animState keys=\"" `isInfixOf`) appLines))
  gateAssert "privmask site: [ANIMUNIT-ORACLE] PET o= is not masked" (siteOk petSite)
  gateAssert "privmask site: [ANIMUNIT-ORACLE] FIRST-MISMATCH avatar= is not masked" (siteOk mismSite)
  gateAssert "privmask site: [GROUPS] invitee= is not masked" (siteOk inviteSite)
  gateAssert "privmask site: [STORE-ORPHAN] uuid= does not use storeOrphanUuidField"
    (any (\l -> "++ storeOrphanUuidField (" `isInfixOf` l) appLines && not (any ("\":uuid=\" ++ fmtOrphanUuid (csoOrphanFullId" `isInfixOf`) appLines))
  gateAssert "privmask site: engine [ALPHAHIDE] avu= prints key digits"
    ("bgLogTag(avu)" `isInfixOf` alphaSite && "kv.first, avuTag.c_str()," `isInfixOf` alphaSite
       && not ("kv.first, avu," `isInfixOf` alphaSite))
  -- NEGCTL for the site reader: the old source text must fail it
  gateAssert "privmask NEGCTL: the site reader accepts the old [UNDRAWN] source line"
    (not (siteOk "putStrLn $ \"[UNDRAWN] f=\" ++ show frameCount ++ \" av=\" ++ take 8 (uuidToString (soFullID av'))"))
  -- (4) the camera lines (2026-12-15): camLog writes the in-viewer console AND the run
  -- log, and eleven of its calls carried a resident's name (one also the key's first 8
  -- hex digits). Those calls go through camLogAv, whose run-log copy is masked; a
  -- camLog call that unpacks a name, reads a name field or prints a key is refused.
  evh <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "GUI" </> "EventHandlers.hs")
  let evhLines = lines evh
      camLeakWords :: [String]
      camLeakWords = ["T.unpack", "Name", "uuidToString"]
      camNameLeak :: String -> Bool
      camNameLeak l = "camLog gs" `isInfixOf` l && any (`isInfixOf` l) camLeakWords
      camAvCalls = length (filter (\l -> "camLogAv gs \"[Camera] " `isInfixOf` l) evhLines)
  gateAssert "privmask site: a camLog call prints a resident's name or key in clear"
    (not (any camNameLeak evhLines))
  gateAssert "privmask site: camLogAv run-log copy is not masked"
    (any (\l -> "putStrLn (pre ++ maskAvatarName (T.unpack name) ++ post ++ maskedKey)" `isInfixOf` l) evhLines
       && any (\l -> "kPre ++ maskAvatarId uuid36 ++ kPost" `isInfixOf` l) evhLines)
  gateAssert ("privmask site: camLogAv calls = " ++ show camAvCalls ++ ", want 11") (camAvCalls == 11)
  gateAssert "privmask NEGCTL: the camLog reader accepts the old focus line"
    (camNameLeak "      camLog gs $ \"[Camera] Focused on \" ++ T.unpack (naName na)")
  gateAssert "privmask NEGCTL: the camLog reader accepts the old not-in-region line"
    (camNameLeak "          camLog gs $ \"[Camera] \" ++ T.unpack name ++ \" is not in this region (uuid \"")
  -- (5) 2026-12-16: the user's OWN name / key / Current Outfit folder, group keys and
  -- names, and parcel music addresses. Each fragment below is the text an old printer
  -- carried; none may come back in the files that held them (a source read, like (3)).
  let ownGroupStreamFiles =
        [ "src/Viewer/Login.hs", "app/OpenGirl.hs", "src/Viewer/AttachmentRez.hs"
        , "src/Viewer/UdpCircuit.hs", "src/Viewer/EventQueue.hs", "src/Viewer/CallbackWiring.hs"
        , "src/Viewer/LoginProfiles.hs", "src/Viewer/PreSession.hs"
        , "src/Viewer/GUI/MessageWiring.hs", "src/Audio/WorkerMain.hs", "src/Audio/Stream.hs" ]
      oldPrinters :: [String]
      oldPrinters =
        [ "Agent: \" ++ lcFirstName", "Agent: \" ++ uuidToString agentId", "COF folder: \" ++ uuidToString cofId"
        , "Agent ID:   \" ++ uuidToString", "myId=\" ++ uuidToString myId", "COF contents: \" ++ uuidToString"
        , "take 8 (uuidToString groupId)", "take 8 (uuidToString gid)", "++ uuidToString groupId"
        , "take 8 sessionId", "take 8 groupIdStr", "\" ++ show gname"
        , ": \" ++ url", "++ nextURI", "++ psURL ps", "Redirect -> \" ++ newUrl"
        , "Music=\" ++ show musicURL", "music=\" ++ show musicURL"
        , "account=\" ++ first", "Logging in as \" ++ first", "\"profile @\" ++ T.unpack", "\"profile@\" ++ T.unpack"
        , "profile=\" ++ T.unpack profileId", "++ visibleMessage ++ \" legacy_search" ]
      oldPrinterIn :: String -> Bool
      oldPrinterIn l = any (`isInfixOf` l) oldPrinters
  srcs5 <- mapM (\rel -> (,) rel . lines . BSC.unpack <$> BS.readFile (root </> rel)) ownGroupStreamFiles
  let hits5 = [ rel ++ ":" ++ show n | (rel, ls) <- srcs5, (n, l) <- zip [1 :: Int ..] ls, oldPrinterIn l ]
  gateAssert ("privmask site: own identity / group key / stream address printed raw at " ++ intercalate ", " hits5)
    (null hits5)
  gateAssert "privmask NEGCTL: the old-printer reader accepts the old ActivateGroup line"
    (oldPrinterIn "  putStrLn $ \"[UDP] Sent ActivateGroup for \" ++ take 8 (uuidToString groupId) ++ \"...\"")
  gateAssert "privmask NEGCTL: the old-printer reader accepts the old login key line"
    (oldPrinterIn "      putStrLn $ \"[Login] Success! Agent: \" ++ uuidToString agentId")
  gateAssert "privmask NEGCTL: the old-printer reader accepts the old stream line"
    (oldPrinterIn "  hPutStrLn stderr $ \"[AudioWorker] Starting stream: \" ++ url")
  -- (6) 2026-12-21 [SEC-5]: words people write. The kit's README promises that the run log holds
  -- nothing anyone said, but these printers wrote the whole text of an invitation or offer, every
  -- clicked link (a profile link holds that avatar's key), the search words, and the letters of a
  -- chat line that are not plain ASCII (= the text itself for a Japanese or Russian writer).
  let secretText = "Dinner on Friday? https://example.org/x?code=4711"
      textFiles =
        [ "src/Viewer/UdpCircuit.hs", "src/Viewer/GUI/EventHandlers.hs", "src/Viewer/GUI/MessageWiring.hs"
        , "src/Viewer/CallbackWiring.hs", "app/OpenGirl.hs", "src/Viewer/GUI/Panels.hs" ]
      oldTextLines =   -- the printers as they were: (the fragment to refuse, the old source line)
        [ ("msg=\" ++ show message", "++ \" msg=\" ++ show message ++ \" bucketLen=\" ++ show (BS.length bucket)")
        , ("BS.take 256 bucket", "++ \" hex=\" ++ concatMap hexByte (BS.unpack (BS.take 256 bucket))")   -- an offer's bucket holds the item's name
        , ("launch threw: \" ++", "Left (e :: SomeException) -> Left (\"launch threw: \" ++ take 160 (show e))")   -- goes behind "browser FAILED: "
        , ("url=\" ++ u", "note (\"url=\" ++ u ++ \" -> browser\")")
        , ("DirFindQuery(groups): \" ++ show", "putStrLn $ \"[GROUPS] Sent DirFindQuery(groups): \" ++ show searchText")
        , ("DirFindQuery: \" ++ show", "putStrLn $ \"[EVENTS] Sent DirFindQuery: \" ++ show queryStr ++ \" flags=\"")
        , ("DirPlacesQuery: \" ++ show", "putStrLn $ \"[PLACES] Sent DirPlacesQuery: \" ++ show searchText ++ \" flags=\"")
        , ("MapNameRequest for '\" ++", "putStrLn $ \"[MAP] Sent MapNameRequest for '\" ++ name ++ \"'\"")
        , ("had no match for '\" ++", "dbgLog $ \"[MAP-DBG] reply had no match for '\" ++ T.unpack needle ++ \"'\"")
        , ("needle='\" ++", "dbgLog $ \"[MAP-DBG] needle='\" ++ T.unpack needle ++ \"' pick=\" ++ pickTag")
        , ("-> T.unpack n) pendingTp", "show (fmap (\\(n,_,_,_) -> T.unpack n) pendingTp)")
        , ("(T.unpack . mwRegion)", "dbgLog $ \"[MAP-DBG] pendingTp=\" ++ show (fmap (T.unpack . mwRegion) pendingTp)")
        , ("nonAscii=\" ++ unwords", "\" nonAscii=\" ++ unwords (take 16 cps)") ]
      oldTextIn l = any ((`isInfixOf` l) . fst) oldTextLines
      -- a print site of today: its tag, and the mask on that line or the next
      textSites =
        [ ("src/Viewer/UdpCircuit.hs", "\"[IM-BUCKET] dialog=\""), ("src/Viewer/UdpCircuit.hs", "\"[GROUPS] Sent DirFindQuery(groups): \"")
        , ("src/Viewer/UdpCircuit.hs", "\"[EVENTS] Sent DirFindQuery: "), ("src/Viewer/UdpCircuit.hs", "\"[PLACES] Sent DirPlacesQuery: \"")
        , ("src/Viewer/UdpCircuit.hs", "\"[MAP] Sent MapNameRequest for "), ("src/Viewer/GUI/EventHandlers.hs", "link = \"url=\"")
        , ("src/Viewer/CallbackWiring.hs", "\"[MAP-DBG] reply had no match for "), ("src/Viewer/CallbackWiring.hs", "\"[MAP-DBG] pendingTp=\"")
        , ("app/OpenGirl.hs", "\"[MAP-USM] POST MapNameRequest for ") ]
  gateAssert "privmask: maskFreeText shows more than the length" (maskFreeText secretText == "<text 49 chars>")
  srcs6 <- mapM (\rel -> (,) rel . lines . BSC.unpack <$> BS.readFile (root </> rel)) textFiles
  let hits6 = [ rel ++ ":" ++ show n | (rel, ls) <- srcs6, (n, l) <- zip [1 :: Int ..] ls, oldTextIn l ]
      masked (rel, tag) = case [ drop i ls | (r, ls) <- srcs6, r == rel, (i, l) <- zip [0 ..] ls, tag `isInfixOf` l ] of
        [ls] -> "maskFreeText" `isInfixOf` concat (take 2 ls)
        _    -> False   -- gone, or printed twice: look at it again
      bare6 = [ tag | site@(_, tag) <- textSites, not (masked site) ]
  gateAssert ("privmask site: words people wrote are printed raw at " ++ intercalate ", " hits6) (null hits6)
  gateAssert ("privmask site: no maskFreeText at " ++ intercalate ", " bare6) (null bare6)
  -- The line that says how a map answer fits the teleport by name carried the name masked ("needle=") until 2026-12-24.
  -- It carries none now: its whole text stands here, so a name can not come back without this row being looked at.
  let pickLines =
          [ "dbgLog $ \"[MAP-DBG] pick=\" ++ case answer of"
          , "WishGo _ _ -> \"exact\""
          , "WishSuggest _ ms -> \"suggest \" ++ show (length ms)"
          , "WishNotYet -> \"none\"" ]
      picksIn ls = [ map words (take 5 rest) | rest@(l : _) <- tails ls, "[MAP-DBG] pick=" `isInfixOf` l ]
      pickNamesNobody ls = picksIn ls == [ map words (pickLines ++ [ "case answer of" ]) ]
  gateAssert "privmask site: the [MAP-DBG] pick= line is not the one that names no region"
    (pickNamesNobody (concat [ ls | (_, ls) <- srcs6 ]))
  gateAssert "privmask NEGCTL: the pick= reader accepts a line with a name in it"
    (not (pickNamesNobody (map (\l -> if "WishGo" `isInfixOf` l then "WishGo w _ -> \"exact \" ++ T.unpack (mwRegion w)" else l) pickLines ++ [ "case answer of" ]))
      && pickNamesNobody (pickLines ++ [ "case answer of" ]))
  gateAssert "privmask site: [IM-BUCKET] prints the bucket's bytes for more than a group invitation"
    (case [ drop i ls | (r, ls) <- srcs6, r == "src/Viewer/UdpCircuit.hs", (i, l) <- zip [0 ..] ls, "concatMap hexByte (BS.unpack (BS.take 20 bucket" `isInfixOf` l ] of
       [ls] -> "if dialog == fromEnum IM_GROUP_INVITATION then \" hex=\"" `isInfixOf` concat (take 1 ls)
       _    -> False)
  gateAssert "privmask NEGCTL: the text reader accepts an old printer" (all (oldTextIn . snd) oldTextLines)
  -- (7) 2026-12-22: the login name on the login path (seven printers; the old ones printed it
  -- at every login). A planted name goes through each printer: it never shows, and all seven
  -- lines carry ONE tag, the one maskAvatarName gives the name.
  let loginCases :: [(String, String, String)]   -- first name, last name, saved login's id
      loginCases = [ ("Zzfirst", "Zzlast", "zzfirst.zzlast"), ("Zzsingle", "Resident", "zzsingle") ]
      loginLines :: (String, String, String) -> [String]
      loginLines (f, l, pid) =
        loginIdentityLines (ResolvedCredentials (CredentialFields f l "zzpassword") (OriginProfile (T.pack pid)))
          ++ [ loggingInLine f l
             , unsealFailureLine (T.pack pid) "password" 5
             , renderCredentialErrorForLog (CredentialStaleLastUsed (T.pack pid))
             , "source=" ++ renderRejectedSourceForLog (RejectedProfile (T.pack pid)) ]
      oldLoginLines :: (String, String, String) -> [String]
      oldLoginLines (f, l, pid) =
        [ "[LOGIN-SOURCE] resolved=profile @" ++ pid ++ " menu=OFF"
        , "Reading credentials... (profile @" ++ pid ++ ")"
        , "[Login] account=" ++ f ++ " " ++ l ++ "  (from profile @" ++ pid ++ ")"
        , "Logging in as " ++ f ++ " " ++ l ++ "..."
        , "unseal failed profile=" ++ pid ++ " field=password err=0x00000005"
        , "last-used profile no longer exists: " ++ pid
        , "source=profile@" ++ pid ]
      showsName :: String -> Bool
      showsName line = "zz" `isInfixOf` map toLower line
  forM_ loginCases $ \c@(f, l, _) -> do
    gateAssert ("privmask: a login line prints the login name: " ++ show (filter showsName (loginLines c)))
      (length (loginLines c) == 7 && not (any showsName (loginLines c)))
    gateAssert "privmask: the login lines do not all carry the account's one tag"
      (all (maskAvatarName (f ++ " " ++ l) `isInfixOf`) (loginLines c))
    gateAssert "privmask NEGCTL: the login-name reader accepts an old login line"
      (length (oldLoginLines c) == 7 && all showsName (oldLoginLines c))
  gateAssert "privmask: two accounts share one login tag"
    (maskProfileId "zzfirst.zzlast" /= maskProfileId "zzsingle")
  gateAssert "privmask: the login window lost the account name of a stale login"
    (showsName (renderCredentialError (CredentialStaleLastUsed "zzfirst.zzlast")))
  gateAssert "privmask site: app/OpenGirl.hs does not print the login lines through the masked printers"
    (all (\s -> any (s `isInfixOf`) appLines)
       [ "mapM_ putStrLn (loginIdentityLines resolved)", "putStrLn (loggingInLine first lastN)"
       , "++ renderCredentialErrorForLog credentialError ++ \" legacy_search=\"" ])
  gateAssert "privmask NEGCTL: the old-printer reader accepts the old account line"
    (oldPrinterIn "          putStrLn $ \"[Login] account=\" ++ first ++ \" \" ++ lastN")
  privacyMaskPeopleSuite root
  putStrLn ("PRIVACY_MASK keys=" ++ show (length keys) ++ " printers=PASS negctl=PASS sites=10 PASS"
            ++ " own/group/stream files=" ++ show (length srcs5) ++ " PASS"
            ++ " written words files=" ++ show (length srcs6) ++ " sites=" ++ show (length textSites) ++ " PASS login lines=7 PASS")
  where
    uuidStr k = maybe k uuidToString (uuidFromString k)

-- (8) 2026-12-25: OTHER PEOPLE in the lines about objects. A resident is a scene object too (PCode 47), so a line
-- that prints "the object's" key or name prints a person's as soon as it is one. The parts above know the names of
-- variables; here are the eight places by name, and every run-log statement of the viewer by KIND of value: a
-- person's key field turned into text without a mask, whatever the variable is called.
privacyMaskPeopleSuite :: FilePath -> IO ()
privacyMaskPeopleSuite root = do
  let keys, names :: [String]
      keys  = [ "572b154c-3c46-4b01-9a5e-0123456789ab", "36BE2729-AAAA-4BBB-8CCC-DDDDEEEEFFFF" ]
      names = [ "Zzfirst Zzlast", "zzsingle", "Zzfirst Resident" ]
  gateAssert "privmask: objectKeyForLog shows a person's key or hides a thing's"
    (all (\k -> objectKeyForLog True k == maskAvatarId k && not (logLineHasKey k (objectKeyForLog True k))
                  && objectKeyForLog False k == k) keys)
  gateAssert "privmask: objectNameForLog shows a person's name or hides a thing's"
    (all (\n -> objectNameForLog True n == maskAvatarName n && not ("zz" `isInfixOf` map toLower (objectNameForLog True n))
                  && objectNameForLog False n == n) names)
  gateAssert "privmask: a person without a name yet is not (unknown) in the log"
    (objectNameForLog True "(unknown)" == "(unknown)")
  files <- (++) <$> haskellSourcesUnder (root </> "src") <*> haskellSourcesUnder (root </> "app")
  gateAssert "privmask.people: found too few .hs files under src/ + app/" (length files > 100)
  srcs <- fmap concat . forM files $ \p -> do
    body <- BS.readFile p
    let rel = map (\c -> if c == '\\' then '/' else c) (makeRelative root p)
        ls = lines (filter (/= '\r') (BSC.unpack body))
    pure [ (rel, (ls, personKeyNames ls)) | any (`BS.isInfixOf` body) (map BSC.pack ("show uuid" : "maskUuidsIn" : personKeyFields)) ]
  let dlb, pick, app, udp, sai, att, cof, avKey :: String
      dlb   = "src/Viewer/Frame/DrawLoopBody.hs"
      pick  = "src/Viewer/ObjectPicking.hs"
      app   = "app/OpenGirl.hs"
      udp   = "src/Viewer/UdpCircuit.hs"
      sai   = "src/Viewer/StandingAvatarInstruments.hs"
      att   = "src/Viewer/AttachmentRez.hs"
      cof   = "src/Viewer/CofWriter.hs"
      avKey = "uuidToString (soFullID av)"
      fileOf :: String -> ([String], [String])   -- its lines, and the names it gives to such a key
      fileOf rel = maybe ([], []) id (lookup rel srcs)
      -- file, tag (once in the file), the print as it must be, the old print, does the reader by kind see the old one
      sites :: [(String, String, String, String, Bool)]
      sites =
        [ (dlb, "\"[CLOUD-RETIRE] f=\"", "\" uuid=\" ++ maskAvatarId (" ++ avKey ++ ")", "\" uuid=\" ++ " ++ avKey, True)
        , (pick, "\"[ORBIT-FOLLOW] target hit=\"", "++ logKeyOf root", "++ uuidToString (soFullID root)", True)
        , (pick, "\"  FullID:   \"", "++ logKeyOf so", "++ uuidToString (soFullID so)", True)
        , (pick, "\"[Pick] path=\"", "\" name=\" ++ objectNameForLog isAvatarHit (T.unpack name)", "\" name=\" ++ T.unpack name", False)
        , (app, "\" chosenObj=\"", "++ take 8 (logKeyOf so)", "++ take 8 hovUuid", True)
        , (app, "\"[CHILDPROBE-\" ++ tag", "\" av=\" ++ maskAvatarId (uuidToString (cpAvatar cp))", "\" av=\" ++ show (cpAvatar cp)", True)
        , (app, "\"[CHILDPROBE] issue lid=\"", "\" av=\" ++ maskAvatarId (uuidToString uuid)", "\" av=\" ++ show uuid", True)
        , (udp, "\"[SELFANIM] rx region=\"", "\":\" ++ srcKey s ++ \":c\"", "\":\" ++ take 8 (uuidToString s) ++ \":c\"", False)
        , (sai, "\"[COMP-PARENT] class=\"", "++ maskAvatarId (uuidText (cpoOwnerID obs))", "++ uuidText (cpoOwnerID obs)", True)
          -- a packet's first 16 bytes are our own key, an item's people begin at byte 70
        , (udp, "\" TRUNCATED len=\"", "(BS.take 54 (BS.drop 16 payload))", "(BS.take 96 payload)", False)
          -- the start of a server's reply as it came: any key in it is a tag, and no key is cut in two before the mask
        , (att, "\"[Attach] Response first 300 bytes: \"", "take 300 (maskUuidsIn (BS8.unpack (BS8.take 1200 body)))"
          , "BS8.unpack (BS8.take 300 body)", False)
        , (cof, "snippet = map flat", "take 300 (maskUuidsIn (BS8.unpack (BS.take 1200 bodyBytes)))"
          , "BS8.unpack (BS.take 300 bodyBytes)", False) ]
      -- keys of things in such a field, looked at one by one: file, tag, what
      things :: [(String, String, String)]
      things = [ ("src/Viewer/HudCache.hs", "[HUDCACHE]", "soFullID so"), (udp, "[ObjWatch]", "soFullID obj")
               , ("src/Viewer/Frame/HudRender.hs", "[BASELINE]", "soFullID att") ]
      -- the lines round the one that holds the tag (the print word stands up to three lines above it)
      window :: String -> [String] -> [String]
      window tag ls = case [ i | (i, l) <- zip [0 :: Int ..] ls, tag `isInfixOf` l ] of
        [i] -> take 14 (drop (i - 3) ls)
        _   -> []   -- gone, or printed twice: look at it again
      siteOk :: String -> String -> [String] -> Bool
      siteOk want old w = let t = unwords (map (dropWhile isSpace) w) in want `isInfixOf` t && not (old `isInfixOf` t)
      bareSites = [ tag | (rel, tag, want, old, _) <- sites, not (siteOk want old (window tag (fst (fileOf rel)))) ]
      bareKinds = [ rel ++ ":" ++ show n ++ " " ++ tag ++ " " ++ what
                  | (rel, (ls, bound)) <- srcs, (n, tag, what) <- personKeysPrinted bound ls, (rel, tag, what) `notElem` things ]
      defs :: [(String, String)]
      defs = [ (pick, "logKeyOf so = objectKeyForLog (soPCode so == llPcodeAvatar) (uuidToString (soFullID so))")
             , (pick, "isAvatarHit = case mOwner of { Just _ -> True; Nothing -> False }")
             , (udp, "srcKey s | s == self = maskAvatarId (uuidToString s)")
             , (sai, "fullIDForLog o = objectKeyForLog (cpoPCode o == 47) (uuidText (cpoFullID o))") ]
  gateAssert ("privmask site: other people in clear in the run log. By place: " ++ intercalate ", " bareSites
                ++ ". By kind: " ++ intercalate ", " bareKinds) (null bareSites && null bareKinds)
  forM_ defs $ \(rel, def) ->
    gateAssert ("privmask site: no longer in " ++ rel ++ ": " ++ def) (any (def `isInfixOf`) (fst (fileOf rel)))
  -- NEGCTL: the old print put back into today's lines
  forM_ sites $ \(rel, tag, want, old, byKind) -> do
    let (ls, bound) = fileOf rel
        now = window tag ls
        with r = map (T.unpack . T.replace (T.pack want) (T.pack r) . T.pack) now
        seen w = length (personKeysPrinted bound w)
    gateAssert ("privmask NEGCTL: the old print passes, alone or beside the new one, or an unknown one does: " ++ tag)
      (not (any (siteOk want old . with) [old, want ++ " " ++ old, "++ other av"]))
    gateAssert ("privmask NEGCTL: a tag printed twice passes: " ++ tag) (null (window tag (ls ++ now)))
    gateAssert ("privmask NEGCTL: the reader by kind is wrong about today's or the old print: " ++ tag)
      ((seen now, seen (with old)) == (0, if byKind then 1 else 0))
  let controls :: [(String, [String], Int)]
      controls =
        [ ("a text and a comment are no code", ["putStrLn \"[X] " ++ avKey ++ "\"  -- " ++ avKey], 0)
        , ("an escaped quote does not end a text", ["putStrLn (\"a \\\" b\" ++ " ++ avKey ++ ")"], 1)
        , ("a line built far from its print is read too", ["  [ \"[X] class=\" ++ show n", "      ++ \" id=\" ++ " ++ avKey ++ " ]"], 1)
        , ("a text without a tag is no log line", ["f = \"x\" ++ " ++ avKey], 0)
        , ("the lines further in belong to the print", ["putStrLn $ \"[X]\"", "", "  ++ " ++ avKey], 1)
        , ("the next statement does not", ["putStrLn \"[X]\"", "keep (" ++ avKey ++ ")"], 0)
        , ("what stands before the print word is not printed", ["keep (" ++ avKey ++ ") >> putStrLn \"[X]\""], 0)
        , ("a comparison prints no key", ["putStrLn (show (u == soFullID av) ++ show (soFullID av /= u))"], 0) ]
  forM_ controls $ \(what, ls, want) ->
    gateAssert ("privmask control: " ++ what) (length (personKeysPrinted [] ls) == want)
  putStrLn ("PRIVACY_MASK_PEOPLE places=" ++ show (length sites) ++ " files=" ++ show (length srcs) ++ " negctl=PASS PASS")

-- | The fields that hold a resident's key (soFullID as soon as the object is an avatar).
personKeyFields :: [String]
personKeyFields = [ "soFullID", "csoFullId", "cpAvatar", "cpoFullID", "cpoOwnerID" ]

-- | The words of a source line. The inside of a text and a comment are no code; a text that begins with a log tag
-- ("[CLOUD-RETIRE] ..") is the word "[ (a quote and a bracket), every other text is "".
codeWords :: String -> [String]
codeWords s = case dropWhile isSpace s of
    []                                       -> []
    '"' : '[' : c : r | c `elem` ['A' .. 'Z'] -> "\"[" : codeWords (afterText r)
    '"' : r                                  -> "\"\"" : codeWords (afterText r)
    '\'' : '"' : '\'' : r                    -> codeWords r
    t | length (dashed t) > 1 && all (== '-') (dashed t) -> []
    c : r | inWord c                         -> let (w, r') = span inWord (c : r) in w : codeWords r'
          | otherwise                        -> [c] : codeWords r
  where
    dashed = takeWhile (not . isSpace)
    inWord c = isAlphaNum c || c == '_' || c == '\''
    afterText ('\\' : _ : r) = afterText r
    afterText ('"' : r)      = r
    afterText (_ : r)        = afterText r
    afterText []             = []

-- | What may stand between a mask and the field: maskAvatarId (uuidToString (soFullID av)).
keyWrapWords :: [String]
keyWrapWords = [ "(", "$", ".", "uuidToString", "uuidToShortString", "uuidText", "show", "T", "pack", "unpack" ]

-- | Names a file gives to such a key: x = uuidToString (soFullID so), cut or not.
personKeyNames :: [String] -> [String]
personKeyNames ls = nub
  [ x | l <- ls, any (`isInfixOf` l) personKeyFields
      , x : "=" : r <- [filter (`notElem` ["let", "!"]) (codeWords l)], any (`elem` r) ["uuidToString", "uuidText"]
      , w : _ <- [dropWhile (\t -> t `elem` keyWrapWords || t == "take" || all isDigit t) r], w `elem` personKeyFields ]

-- | The run-log statements that turn a person's key into text without a mask: line, first word of the text, what.
-- A statement = the line with the print word or the log tag (a pure function may build the line for a print far away)
-- and the lines below it that stand further in.
personKeysPrinted :: [String] -> [String] -> [(Int, String, String)]
personKeysPrinted bound = go . zip [1 ..]
  where
    go [] = []
    go ((n, l) : rest)
      | not (any (`elem` printWords) (codeWords l)) = go rest
      | otherwise =
          let (more, rest') = span (\(_, m) -> all isSpace m || indent m > indent l) rest
              ws = dropWhile (`notElem` printWords) (concatMap codeWords (l : map snd more))
              tag = takeWhile (not . isSpace) (drop 1 (dropWhile (/= '"') l))
          in [ (n, tag, what) | (before, w : after) <- zip (scanl (flip (:)) [] ws) (tails ws), Just what <- [printed before w after] ]
               ++ go rest'
    indent = length . takeWhile (== ' ')
    -- before = the words before w, the nearest one first
    printed before w after
      | w `elem` personKeyFields && not (masked || compared) = Just (unwords (w : take 1 after))
      | w == "uuid" && take 1 before == ["show"] && not masked = Just "show uuid"
      | w `elem` bound && (take 1 uncut == ["$"] || take 2 uncut == ["+", "+"]) = Just w
      | otherwise = Nothing
      where
        user = take 1 (dropWhile (`elem` keyWrapWords) before)
        masked = any ("mask" `isPrefixOf`) user
        compared = user == ["="] || take 2 (drop 1 after) `elem` [["=", "="], ["/", "="]]
        uncut = case before of
          d : "take" : r | all isDigit d -> r
          _                              -> before
    printWords :: [String]
    printWords = [ "putStrLn", "putStr", "hPutStrLn", "hPutStr", "printf", "hPrintf", "musicLog", "tpLog", "cofwLog"
                 , "camLog", "rlvInvLog", "landmarkLog", "ofLog", "invwLog", "\"[" ]

-- [SEED] lane-HUNTH 2026-12-22: config/panel_layout_default.ini is the window layout a new user starts with. ImGui
-- saves a window under its title, and a notice's title is made from data ("<title>##toast_<id>", Panels.hs
-- renderOneToast), so a layout saved in a real session holds names of people and places. The shipped one holds no
-- notice. CONTROL: a made-up layout with one notice counts 1, one without counts 0. A failure says how many
-- sections there are, never their titles.
layoutSeedSuite :: FilePath -> IO ()
layoutSeedSuite root = do
  gateAssert "layout_seed.control: a made-up layout with one saved notice must count 1"
    (length (layoutNotices "[Window][Chat##hs]\nPos=0,0\n\n[Window][Somebody##toast_0]\nPos=1540,87\nCollapsed=0\n") == 1)
  gateAssert "layout_seed.control: a made-up layout without a notice must count 0"
    (null (layoutNotices "[Window][Chat##hs]\nPos=0,0\nCollapsed=0\n"))
  seed <- layoutSeedText root
  let windows = length (filter ("[Window][" `isPrefixOf`) (lines seed))
      notices = length (layoutNotices seed)
  gateAssert ("layout_seed.windows: config/panel_layout_default.ini holds " ++ show windows
              ++ " [Window] lines, want at least 5")
    (windows >= 5)
  gateAssert ("layout_seed.notices: config/panel_layout_default.ini holds " ++ show notices
              ++ " saved notice section(s), want 0: delete every section with ##toast_ in its header")
    (notices == 0)
  putStrLn ("LAYOUT_SEED_GATE PASS windows=" ++ show windows ++ " notices=" ++ show notices)

-- | The saved notices of an ImGui layout text: its section headers with "##toast_" in the window title.
layoutNotices :: String -> [String]
layoutNotices = filter ("##toast_" `isInfixOf`) . lines

-- | The shipped layout's text. The QC box checks out only some folders and config/ is not one of them
-- (tools/remote_build_BoxName.ps1, $qcSparse): there it is the committed file, HEAD's, read through git.
layoutSeedText :: FilePath -> IO String
layoutSeedText root = do
  let path = root </> "config" </> "panel_layout_default.ini"
  here <- doesFileExist path
  if here
    then BSC.unpack <$> BS.readFile path
    else do
      git <- findExecutable "git"
      (code, out, _) <- case git of
        Just exe -> readProcessWithExitCode exe ["-C", root, "show", "HEAD:config/panel_layout_default.ini"] ""
        Nothing  -> pure (ExitFailure 1, "", "")
      gateAssert "layout_seed.file: config/panel_layout_default.ini is neither in this checkout nor (git show) in its HEAD"
        (code == ExitSuccess)
      pure out

-- | SITTING ON THE GROUND (12-23): the flag rides along in every update while she sits, so each thing that ends the sitting has
-- to take it away: Stand Up, a walk key, a teleport (our request, the arrival, somebody's offer inside the region), a seat.
-- The rows run the real functions on a circuit that was never connected; the frame loop's own lines are read as text.
groundSitRows :: FilePath -> IO ()
groundSitRows root = do
  terrain <- newTerrainState
  rows <- bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
    let noOne = LLUUID (BS.replicate 16 0)
        chair = LLUUID (BS.replicate 16 7)
        sitFlag, stand :: Word32
        sitFlag = 0x00020000
        stand = 0x00010000
    cfg <- newUdpConfig sock noOne noOne 0 terrain  -- never connected, no packet leaves the machine
    let flagsNow = readTVarIO (ucControlFlags cfg)
        frame walking onSeat = do  -- the frame loop's write: the sit flag anew, a waiting "stand up" stays
          atomically $ do
            sit <- groundSitStep walking onSeat
            old <- readTVar (ucControlFlags cfg)
            writeTVar (ucControlFlags cfg) (sit .|. (old .&. stand))
          flagsNow
        quiet = frame False False
        heartbeat = atomically $ do  -- the sender takes "stand up" away once it has gone out
          old <- readTVar (ucControlFlags cfg)
          writeTVar (ucControlFlags cfg) (old .&. sitFlag)
        sitting = do
          atomically (writeTVar (ucControlFlags cfg) 0)
          groundSitStart
          quiet
        -- what goes out right after it, before any frame; in the next frame; after the sender; and does she still sit
        ending :: IO a -> IO (Word32, Word32, Word32, Bool)
        ending what = do
          _ <- sitting
          _ <- what
          atOnce <- flagsNow
          next <- quiet
          heartbeat
          later <- quiet
          still <- isGroundSitting
          pure (atOnce, next, later, still)
        stoodUp = (stand, stand, 0, False)
    first <- sitting
    held <- quiet
    walked <- ending (frame True False)
    stood <- ending (sendStand cfg)
    toRegion <- ending (sendTeleportToRegion cfg 7 128 128 30)
    home <- ending (sendTeleportHome cfg)
    arrived <- ending (noteHandOff (Just 7) >> arriveByTeleport cfg 7)
    border <- ending (noteHandOff Nothing >> arriveByTeleport cfg 7)
    offer <- ending (standFromGround cfg)
    offerOnSeat <- do
      groundSitForget
      atomically (writeTVar (ucControlFlags cfg) 0)
      standFromGround cfg
      flagsNow
    asked <- ending (sendSitRequest cfg chair (0, 0, 0))
    refusedThenWalks <- frame True False >> isGroundSitting
    seated <- ending (sendSitRequest cfg chair (0, 0, 0) >> frame False True)
    byScript <- ending (frame False True)
    again <- ending (sendSitRequest cfg chair (0, 0, 0) >> groundSitStart)
    session <- ending groundSitForget
    groundSitForget
    teleportRequestClear
    pure
      [ ("the flag is not held while she sits", (first, held) == (sitFlag, sitFlag))
      , ("a walk key doesn't end it", walked == (0, 0, 0, False))
      , ("Stand Up doesn't end it", stood == stoodUp)
      , ("a teleport to a region doesn't end it", toRegion == stoodUp)
      , ("a teleport home or to a landmark doesn't end it", home == stoodUp)
      , ("the arrival doesn't end it", arrived == stoodUp)
      , ("a walk over a border ends it", border == (sitFlag, sitFlag, sitFlag, True))
      , ("a teleport inside the region by an offer doesn't end it", offer == stoodUp)
      , ("a teleport inside the region throws her off a seat", offerOnSeat == 0)
      , ("the flag rides along after a seat was asked for, or a refused seat counts as standing", asked == (0, 0, 0, True))
      , ("a walk key after a refused seat doesn't end it", not refusedThenWalks)
      , ("a seat doesn't end it", seated == (0, 0, 0, False))
      , ("a seat that a script gave her doesn't end it", byScript == (0, 0, 0, False))
      , ("after a refused seat she can't sit on the ground again", again == (0, sitFlag, sitFlag, True))
      , ("a new session begins on the ground", session == (sitFlag, 0, 0, False))
      ]
  app <- source ("app" </> "OpenGirl.hs")
  wiring <- source ("src" </> "Viewer" </> "CallbackWiring.hs")
  let code = filter (not . ("--" `isPrefixOf`) . dropWhile isSpace)  -- what is commented out doesn't count
      appCode = code app
      sent = take 4 (dropWhile (not . ("groundSitFlag <- groundSitStep (walkBits /= 0) seatedNow" `isInfixOf`)) appCode)
      says piece = length (filter (piece `isInfixOf`) appCode)
      wired =
        [ ("the frame loop doesn't step it, or drops the flag"
          , any ("modifyTVar' (ucControlFlags udpCfg)" `isInfixOf`) sent && any (".|. groundSitFlag .|." `isInfixOf`) sent)
        , ("something else in the frame loop puts the flag on", says "0x00020000" == 0 && says "agentControlSitOnGround" == 0)
        , ("Stand Up or Sit on the ground is not wired", says "vaStandUp         = sendStand udpCfg" == 1
            && says "vaGroundSit       = groundSitStart" == 1)
        , ("a walk key doesn't stand her up from the ground", says "groundSitWas <- isGroundSitting" == 1
            && says "autoStand = (seatedNow || groundSitWas) && walkBits /= 0" == 1)
        , ("a new session doesn't forget it", says "groundSitForget" == 1)
        , ("one of the two ends of a teleport inside the region doesn't ask"
          , length (filter ((== ["standFromGround", "udpCfg"]) . words) (code wiring)) == 2)
        ]
      wrong = [ name | (name, False) <- rows ++ wired ]
  gateAssert ("ground sit: " ++ intercalate "; " wrong) (null wrong)
  putStrLn "CHECK GROUND-SIT PASS"
  where source path = lines . BSC.unpack <$> BS.readFile (root </> path)

-- | JUMP + LANDING (2026-12-22): the frame loop steps the rule and sends both signals. The rule itself is checked by
-- autoFinish_rule and autoFinish_scenes (Viewer.Properties). A merge that loses this block in app/OpenGirl.hs would freeze
-- everybody who presses Space, without an error anywhere.
jumpLandingRows :: FilePath -> IO ()
jumpLandingRows root = do
  app <- BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  let code = filter (not . ("--" `isPrefixOf`) . dropWhile isSpace) (lines app)  -- what is commented out doesn't count
      block = takeWhile (not . ("ctrlFlags1 = " `isInfixOf`))
                (dropWhile (not . ("= autoFinishStep (isUp inp) flying dt" `isInfixOf`)) code)
      has piece = any (piece `isInfixOf`) block
      indent = length . takeWhile (== ' ')
      under line = concat (take 1 [ takeWhile ((> indent l) . indent) rest | l : rest <- tails block, line `isInfixOf` l ])
  gateAssert "jump: the frame loop does not step autoFinishStep" (not (null block))
  gateAssert "jump: the new state is not kept" (has "writeIORef autoFinishRef $! afSt'")
  gateAssert "jump: the animation stop is not sent" (has "sendAgentAnimation udpCfg [(animId, False)]")
  gateAssert "jump: the finish flag is not queued"
    (has "when withFlag $ atomically $ modifyTVar' (ucControlFlags udpCfg) (.|. agentControlFinishAnim)")
  -- a quick tap: stepped with the real key, kept, and in the flags that go out (jumpTap_rule, jumpTap_heard check the rule)
  let sent = take 3 (dropWhile (not . ("modifyTVar' (ucControlFlags udpCfg) $ \\old ->" `isInfixOf`)) (lines app))
  gateAssert "jump: a quick tap of Space is not kept for the sender"
    (has "= jumpTapStep (isUp inp) flying dt tapSt" && has "writeIORef jumpTapRef $! tapSt'"
       && any ("(if upTapped then agentControlUpPos else 0)" `isInfixOf`) sent)
  -- the same write once a frame must keep a finish flag that waits for the sender, and only a replay is silent
  gateAssert "jump: the frame loop wipes the finish flag before it is sent"
    (any ("(old .&. (0x00010000 .|. agentControlFinishAnim))" `isInfixOf`) sent)
  gateAssert "jump: the two signals are not sent outside a replay" (has "unless replayAF $ do")
  -- every other animation of ours that runs out, an AO's pre-jump above all (ownAnims_rule, ownAnims_scenes check the rule)
  gateAssert "jump: the frame loop does not step ownAnimsStep, or loses its state"
    (has "= ownAnimsStep dt ownSt oaSt" && has "writeIORef ownAnimsRef $! oaSt'")
  gateAssert "jump: the stop for an animation of an AO is not sent outside a replay"
    (has "unless (replayOA || null oaOver) $ do"
       && has "sendAgentAnimation udpCfg [ (animId, False) | Just animId <- map uuidFromString oaOver ]")
  gateAssert "jump: our own avatar's missing animations are not asked for first"
    (any ("| st <- maybe id (:) (Map.lookup (ucAgentId udpCfg) preStates) (Map.elems preStates)" `isInfixOf`) (lines app))
  -- the hover pose after a teleport (tpHover_scenes checks the rule)
  gateAssert "hover: the frame loop does not step tpHoverStep with the teleports counted, or loses its state"
    (has "arrivals <- readIORef tpArrivalsRef" && has "= tpHoverStep arrivals flying dt thListed thSt" && has "writeIORef tpHoverRef $! thSt'")
  gateAssert "hover: the frame loop asks for another avatar's list, doesn't know the sources, or reads them before the list"
    ([ w | l <- block, w : "<-" : _ <- [words l], w `elem` ["thOwn", "thSourced"] ] == ["thOwn", "thSourced"]
       && has "thOwn <- Map.lookup (ucAgentId udpCfg) <$> readIORef avatarAnimStateRef"
       && has "thSourced <- readIORef selfAnimSourcedRef"
       && has "thListed = maybe False (tpHoverListed thSourced) thOwn")
  gateAssert "hover: our stop is not sent, or in a replay too"
    (any ("when thStop $ sendAgentAnimation udpCfg [ (animId, False) | Just animId <- [uuidFromString tpHoverKey] ]" `isInfixOf`)
         (under "unless replayTH $ do"))
  putStrLn "CHECK ANIMEND PASS"
  tpArrivalRows root

-- | ARRIVING BY A TELEPORT (12-23): the first update to the new region says stand up, once for each TeleportFinish. Behind a
-- border it never does: a driver would be thrown out of the vehicle.
tpArrivalRows :: FilePath -> IO ()
tpArrivalRows root = do
  let source path = lines . BSC.unpack <$> BS.readFile (root </> path)
  handler <- source ("src" </> "Viewer" </> "TeleportHandler.hs")
  wiring <- source ("src" </> "Viewer" </> "CallbackWiring.hs")
  udp <- source ("src" </> "Viewer" </> "UdpCircuit.hs")
  terrain <- newTerrainState
  rows <- bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
    let noOne = LLUUID (BS.replicate 16 0)
    cfg <- newUdpConfig sock noOne noOne 0 terrain  -- never connected, nothing is sent
    let arrive region = do
          atomically (writeTVar (ucControlFlags cfg) 1)  -- she walks
          byTeleport <- arriveByTeleport cfg region
          flags <- readTVarIO (ucControlFlags cfg)
          pure (byTeleport, flags)
    count0 <- readIORef tpArrivalsRef
    noteHandOff (Just 7)
    first <- arrive 7
    again <- arrive 7
    noteHandOff (Just 7)
    noteHandOff Nothing
    border <- arrive 7
    noteHandOff (Just 8)
    other <- arrive 7
    count1 <- readIORef tpArrivalsRef
    countTpArrival
    count2 <- readIORef tpArrivalsRef
    let pose = maybe noOne id (uuidFromString "4ae8016b-31b9-03bb-c401-b1ea941db41d")
        walk = maybe noOne id (uuidFromString "6ed24bd8-91aa-4b12-ccc7-c97c857ab4e0")
        object = LLUUID (BS.replicate 16 7)
        sourced animSrcs = noteOwnAnimSources animSrcs >> Set.member pose <$> readIORef selfAnimSourcedRef
    sources <- mapM sourced [[(pose, noOne)], [(walk, noOne), (pose, object)], [(walk, object), (pose, noOne)], []]
    pure
      [ ("the first update after a teleport doesn't say stand up", first == (True, 0x00010001))
      , ("one TeleportFinish counts for two arrivals", again == (False, 1))
      , ("a driver is told to stand up behind a border", border == (False, 1))
      , ("a teleport to another region counts for this one", other == (False, 1))
      , ("the teleports are not counted, or a border is", (count1, count2) == (count0 + 1, count0 + 2))
      , ("a pose that an object plays counts as the region's own, or the other way round", sources == [False, True, False, False])
      ]
  let after = [ take 3 rest | rest@(l : _) <- tails handler, "resetForTeleport (tcUdpCfg ctx) newSock" `isInfixOf` l ]
      noteBefore = [ takeWhile (/= "--") (words was) | (was, l) <- zip wiring (drop 1 wiring), "teleportSetPending simIp" `isInfixOf` l ]
      finish = ["noteHandOff", "(Just", "regionHandle)"]
      beforeList = takeWhile (not . ("cb senderId anims" `isInfixOf`)) (dropWhile (not . ("handleAvatarAnimation cfg payload = do" `isInfixOf`)) udp)
      wired =
        [ ("the teleport doesn't ask how we arrived", length after == 1 && any ("arriveByTeleport (tcUdpCfg ctx)" `isInfixOf`) (concat after))
        , ("a hand-off is not noted for what it is, before it goes out", noteBefore == [finish, finish, ["noteHandOff", "Nothing"]])
        , ("a teleport inside the region is not counted", length (filter ((== ["countTpArrival"]) . words) wiring) == 2)
        , ("the sources of our animations are not kept before the list goes on", ["noteOwnAnimSources", "animSrcs"] `elem` map words beforeList)
        ]
      wrong = [ name | (name, False) <- rows ++ wired ]
  gateAssert ("arrival: " ++ intercalate "; " wrong) (null wrong)
  putStrLn "CHECK TP-ARRIVAL PASS"

-- | [SET-HOME] "Set Home Here" (lane-HUNTH, WIRE-1): what it asks for, what it says, and that the button and /sethome are
-- the same thing.
setHomeRows :: FilePath -> IO ()
setHomeRows root = do
  -- The older message, read back along the official message list: its fields, in the list's order.
  official <- BSC.unpack <$> BS.readFile (root </> "tools" </> "recfilter_gate" </> "data" </> "message_template.msg")
  let entry = takeWhile (not . ("}" `isPrefixOf`))
                (dropWhile (not . ("SetStartLocationRequest Low 324" `isInfixOf`)) (lines official))
      fields = [ (name, kind) | l <- entry, ("{" : name : kind : _) <- [words l] ] :: [(String, String)]
      size kind rest = case kind of
        "LLUUID"    -> Just 16
        "U32"       -> Just 4
        "LLVector3" -> Just 12
        "Variable"  -> (+ 1) . fromIntegral . fst <$> BS.uncons rest
        _           -> Nothing :: Maybe Int
      walk [] rest = Just ([], rest)
      walk ((name, kind) : more) rest = case size kind rest of
        Just n | BS.length rest >= n -> do
          (got, left) <- walk more (BS.drop n rest)
          Just ((name, BS.take n rest) : got, left)
        _ -> Nothing
      le32 b = foldr (\byte acc -> acc * 256 + fromIntegral byte) 0 (BS.unpack b) :: Word32
      floats b = [ castWord32ToFloat (le32 (BS.take 4 (BS.drop o b))) | o <- [0, 4, 8] ]
      near want got = length want == length got && and (zipWith (\a b -> abs (a - b) < 0.001) want got)
      me = BS.replicate 16 0xA1
      session = BS.replicate 16 0xB2
  gateAssert "set home: the official message list was not read"
    (map fst fields == ["AgentID", "SessionID", "SimName", "LocationID", "LocationPos", "LocationLookAt"])
  -- our avatar stands at (100.25, 200.5), her middle at 23 m, she is 2 m tall and faces north
  spot <- maybe (throwIO (GateFailure "set home: no place from good numbers")) pure (homeSpot (100.25, 200.5, 23) 2 (pi / 2))
  let message = homeStartMessage me session spot
  gateAssert "set home: the message has the wrong number" (BS.take 4 message == BS.pack [0xFF, 0xFF, 0x01, 0x44])
  case walk fields (BS.drop 4 message) of
    Nothing -> throwIO (GateFailure "set home: the message is shorter than the official list says")
    Just (got, left) -> do
      let field name = maybe BS.empty id (lookup name got)
      gateAssert "set home: the message is longer than the official list says" (BS.null left)
      gateAssert "set home: the message does not carry our ids" (field "AgentID" == me && field "SessionID" == session)
      gateAssert "set home: the region's name is not an empty text" (field "SimName" == BS.pack [1, 0])
      gateAssert "set home: the message does not ask for place 1, the home" (le32 (field "LocationID") == 1)
      gateAssert "set home: the message does not carry the avatar's place, at the feet"
        (near [100.25, 200.5, 22] (floats (field "LocationPos")))
      gateAssert "set home: the message does not carry the direction she faces" (near [0, 1, 0] (floats (field "LocationLookAt")))
  -- the capability gets the same three things
  let at names v = foldl (\cur name -> cur >>= \c -> case c of { LLSDMap m -> Map.lookup name m; _ -> Nothing }) (Just v) names
      real v = case v of { Just (LLSDReal r) -> realToFrac r; _ -> 0 / 0 } :: Float
      asked = either (const LLSDUndefined) id (deserialize (homeRequestXml spot))
      vector part = [ real (at ["HomeLocation", part, axis] asked) | axis <- ["X", "Y", "Z"] ]
  gateAssert "set home: the request does not ask for place 1, the home" (at ["HomeLocation", "LocationId"] asked == Just (LLSDInteger 1))
  gateAssert "set home: the request does not carry the avatar's place, at the feet" (near [100.25, 200.5, 22] (vector "LocationPos"))
  gateAssert "set home: the request does not carry the direction she faces" (near [0, 1, 0] (vector "LocationLookAt"))
  -- places at the edge, and numbers that are none
  gateAssert "set home: a place outside the region is sent" (fmap hsPos (homeSpot (256.4, -3, 0.5) 2 0) == Just (255.5, 0.5, 0))
  gateAssert "set home: an unknown height moves the place" (fmap hsPos (homeSpot (10, 20, 30) (0 / 0) 0) == Just (10, 20, 30))
  gateAssert "set home: a place that is not a number is sent"
    (all isNothing [homeSpot (0 / 0, 20, 30) 2 0, homeSpot (10, 1 / 0, 30) 2 0, homeSpot (10, 20, 30) 2 (0 / 0)])
  -- the grid's answer
  let answer inner = parseHomeReply 200 ("<?xml version=\"1.0\" ?><llsd><map>" <> inner <> "</map></llsd>")
      clear r = case r of { HomeNoAnswer _ -> False; _ -> True }
  gateAssert "set home: a yes is not read as a yes"
    (all ((== HomeSaved) . answer) [ "<key>success</key><boolean>true</boolean>", "<key>success</key><boolean>1</boolean>"
                                   , "<key>success</key><string>true</string>" ])
  gateAssert "set home: a no is not read as a no"
    (all ((== HomeRefused) . answer) ["<key>success</key><boolean>false</boolean>", "<key>success</key><string>false</string>"]
       && parseHomeReply 403 "" == HomeRefused)
  gateAssert "set home: an answer without a yes or no is taken for one"
    (not (any clear [answer "<key>other</key><integer>1</integer>", parseHomeReply 200 "oops", parseHomeReply 502 ""]))
  -- the click, with stand-ins for the region: what is sent, and what the person reads (True = also as a notice)
  let click place cap reply lineCount = do
        sent <- newIORef []
        said <- newIORef []
        let push ref x = atomicModifyIORef' ref (\xs -> (x : xs, ()))
        setHomeHere HomeWires
          { hwPlace = pure place, hwYaw = pure 0, hwCap = pure cap
          , hwAsk = \url s -> push sent (url, s) >> pure reply
          , hwMessage = \s -> push sent ("message", s)
          , hwShow = \notice line -> push said (notice, line) }
        _ <- timeout 5000000 $ let wait = readIORef said >>= \l -> unless (length l >= lineCount) (threadDelay 2000 >> wait) in wait
        (,) <$> (reverse <$> readIORef sent) <*> (reverse <$> readIORef said)
      here = Just ((10, 20, 30), 2)
      spotHere = HomeSpot (10, 20, 29) (1, 0, 0)
  yes <- click here (Just "cap") HomeSaved 2
  no <- click here (Just "cap") HomeRefused 2
  silent <- click here (Just "cap") (HomeNoAnswer "HTTP 502") 2
  old <- click here Nothing HomeSaved 1
  nowhere <- click Nothing (Just "cap") HomeSaved 1
  gateAssert "set home: the capability is not asked once, or something else is sent beside it" (fst yes == [("cap", spotHere)])
  gateAssert "set home: a region without the capability does not get the message" (fst old == [("message", spotHere)])
  gateAssert "set home: something is sent although nobody knows where she is" (null (fst nowhere) && map fst (snd nowhere) == [True])
  gateAssert "set home: OpenGirl does not first say that it only asked"
    (all ((== [(True, homeAskedLine)]) . take 1 . snd) [yes, no, silent, old] && "Asked " `T.isPrefixOf` homeAskedLine)
  gateAssert "set home: the grid's yes is not in the Console" (drop 1 (snd yes) == [(False, "Second Life has set your home here.")])
  gateAssert "set home: a refusal, or no answer, is not shown as a notice" (all ((== [True]) . map fst . drop 1 . snd) [no, silent])
  -- one way for the button and the typed command, the avatar's place, and no home in the log
  handlers <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "GUI" </> "EventHandlers.hs")
  app <- BSC.unpack <$> BS.readFile (root </> "app" </> "OpenGirl.hs")
  own <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "SetHome.hs")
  let calls = [ dropWhile isSpace l | l <- lines handlers, "vaSetHome va" `isInfixOf` l ]
      wiring = takeWhile (not . (", vaFreezeUser" `isInfixOf`)) (dropWhile (not . (", vaSetHome =" `isInfixOf`)) (lines app))
  gateAssert "set home: the button and /sethome are not the same call"
    (length calls == 2 && any ("ButtonClicked 27011 -> vaSetHome va" `isPrefixOf`) calls
       && any ("\"/sethome\" -> vaSetHome va" `isPrefixOf`) calls)
  gateAssert "set home: the frame's wiring does not use the avatar's own place"
    (any ("hwPlace   = homeSelfPlace (scAgentId sc)" `isInfixOf`) wiring && any ("setHomeHere HomeWires" `isInfixOf`) wiring)
  gateAssert "set home: the capability is not asked for at login" (any ((== ", \"HomeLocation\"") . takeWhile (/= '\r') . dropWhile isSpace) (lines app))
  gateAssert "set home: the log names the home's place"
    (length (filter ("putStrLn" `isInfixOf`) (lines own)) == 1 && not (any (`isInfixOf` own) ["show spot", "show s ", "show (hsPos"]))
  loginText <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "Login.hs")
  gateAssert "set home: a release build can print the account's home at login"
    (map (("unless releaseBuild $ putStrLn " `isPrefixOf`) . dropWhile isSpace) (filter ("lu \"home\"" `isInfixOf`) (lines loginText)) == [True])
  putStrLn "CHECK SETHOME PASS"

findRepoRoot :: FilePath -> IO FilePath
findRepoRoot path = do
  found <- doesFileExist (path </> "opengirlH.cabal")
  if found
    then pure path
    else do
      let parent = takeDirectory path
      if parent == path
        then throwIO (GateFailure "cannot locate opengirlH.cabal")
        else findRepoRoot parent

withFreshDirectory :: String -> (FilePath -> IO a) -> IO a
withFreshDirectory label action =
  bracket acquire removePathForcibly (\path -> withCurrentDirectory path (action path))
  where
    safe = take 24 [if isAlphaNum c then c else '-' | c <- label]
    acquire = do
      base <- getTemporaryDirectory
      (path, handle) <- openTempFile base ("m31-" ++ safe ++ "-")
      hClose handle
      removeFile path
      createDirectory path
      pure path

runReducerSelfTest :: FilePath -> IO ()
runReducerSelfTest root = do
  python <- locatePython
  let script = root </> "test" </> "Gate" </> "test_m31_reduce.py"
  (code, stdoutText, stderrText) <- readProcessWithExitCode python [script] ""
  putStr stdoutText
  unless (null stderrText) (putStr stderrText)
  gateAssert "phase0 reducer synthetic/negative suite failed" (code == ExitSuccess)

locatePython :: IO FilePath
locatePython = do
  explicit <- lookupEnv "M31_PYTHON"
  localAppData <- lookupEnv "LOCALAPPDATA"
  localCandidates <- case localAppData of
    Nothing -> pure []
    Just base -> do
      let pythonRoot = base </> "Programs" </> "Python"
      exists <- doesDirectoryExist pythonRoot
      if not exists
        then pure []
        else do
          children <- listDirectory pythonRoot
          pure [pythonRoot </> child </> "python.exe" | child <- reverse (sort children)]
  pathCandidates <- catMaybes <$> mapM findExecutable ["python3", "python"]
  let candidates = maybe [] pure explicit ++ localCandidates ++ pathCandidates
  existing <- filterMFile candidates
  case listToMaybe existing of
    Just path -> pure path
    Nothing -> throwIO (GateFailure "Python 3 not found for reducer self-test")

filterMFile :: [FilePath] -> IO [FilePath]
filterMFile paths = do
  flags <- mapM doesFileExist paths
  pure [path | (path, True) <- zip paths flags]


-- Inventory identity / projection / canonical-worn suite -------------------

inventorySuite :: FilePath -> IO ()
inventorySuite root = do
  inventoryIdentityFixture root
  inventoryProjectionFixture
  inventoryReplaySmokeFixture
  inventoryLow267ParseFixture

-- [LOW267-OFFSET] (2026-11-23): the UpdateCreateInventoryItem (Low 267) block parse, against a body built
-- from the public message template (sha8 1D133208, lines 6021-6054), not from the handler's own comment:
-- AgentData (33 bytes), the InventoryData count byte, then two blocks with distinct non-zero ItemID,
-- FolderID, CallbackID and Name. A count byte of 1 over the same two blocks returns one block.
-- PLANT: one junk byte in front of the body = the same parse started one byte early (the pre-fix start,
-- 33); it must read the first block's ItemID, FolderID and Name wrong, and the gate prints what it read.
inventoryLow267ParseFixture :: IO ()
inventoryLow267ParseFixture = do
  let le32 :: Word32 -> [Word8]
      le32 w = [fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24]]
      block :: Word8 -> Word8 -> Word32 -> String -> Word32 -> [Word8]
      block itemB folderB cbk nme cdt = concat
        [ replicate 16 itemB, replicate 16 folderB             -- ItemID, FolderID
        , le32 cbk                                             -- CallbackID
        , replicate 16 0x51, replicate 16 0x52, replicate 16 0 -- CreatorID, OwnerID, GroupID
        , concatMap le32 (replicate 5 0x7FFFFFFF), [0]         -- Base/Owner/Group/Everyone/NextOwner, GroupOwned
        , replicate 16 0x53, [7, 7]                            -- AssetID, Type 7 (notecard), InvType 7
        , le32 0, [0], le32 0                                  -- Flags, SaleType, SalePrice
        , [fromIntegral (length nme + 1)] ++ map (fromIntegral . fromEnum) nme ++ [0]  -- Name (Variable 1)
        , [1, 0]                                               -- Description ""
        , le32 cdt, le32 0                                     -- CreationDate, CRC
        ]
      body = BS.pack $ concat
        [ replicate 16 0xA1, [1], replicate 16 0xA2            -- AgentID, SimApproved, TransactionID
        , [2]                                                  -- InventoryData count
        , block 0xB1 0xC1 0x01020304 "BG267 one" 1700000001
        , block 0xB2 0xC2 9 "BG267 two" 1700000002
        ]
      u b = LLUUID (BS.replicate 16 b)
      got = [ (iid, fid, nme, aty, cdt, cbk)
            | (iid, fid, nme, aty, _, _, cdt, cbk, _) <- parseUpdateCreateInventoryItem body ]
      want = [ (u 0xB1, u 0xC1, "BG267 one", 7, 1700000001, 0x01020304)
             , (u 0xB2, u 0xC2, "BG267 two", 7, 1700000002, 9) ]
      oneOfTwo = BS.concat [BS.take 33 body, BS.singleton 1, BS.drop 34 body]
      plant = take 1 (parseUpdateCreateInventoryItem (BS.cons 0 body))
      id8 x = take 8 (uuidToString x)
      plantLine = concat [ "item8=" ++ id8 iid ++ " folder8=" ++ id8 fid ++ " name=" ++ show nme ++ " cb=" ++ show cbk
                         | (iid, fid, nme, _, _, _, _, cbk, _) <- plant ]
  gateAssert ("inventory.low267.parse: " ++ show [ (nme, aty, cdt, cbk) | (_, _, nme, aty, cdt, cbk) <- got ])
    (got == want)
  gateAssert "inventory.low267.count-bound" (length (parseUpdateCreateInventoryItem oneOfTwo) == 1)
  gateAssert ("inventory.low267.plant-start33-reads-wrong: " ++ plantLine)
    (case plant of
       [(iid, fid, nme, _, _, _, _, _, _)] -> iid /= u 0xB1 && fid /= u 0xC1 && nme /= "BG267 one"
       _                                -> False)
  putStrLn ("LOW267_PARSE PASS blocks=2 count-bound=1 plant-start33 " ++ plantLine)

inventoryIdentityFixture :: FilePath -> IO ()
inventoryIdentityFixture root = do
  -- These distinct UUIDs collide under the retired abs(hash UUID) mod 5000
  -- routing scheme. Keep the exact pair seeded so this class cannot regress.
  let uuidA = "00000000-0000-0000-0000-000000000009"
      uuidB = "00000000-0000-0000-0000-00000000055a"
      folderId = "30000000-0000-0000-0000-000000000001"
      itemA = fixtureItem "Collision A" uuidA 6 6 fixtureNullUuid
      itemB = fixtureItem "Collision B" uuidB 6 6 fixtureNullUuid
      folder = InvEntryFolder "Exact folder" folderId (-1)
      oldBucket uuid = WidgetIds.widgetHash uuid `mod` 5000
      (frame, errors) = buildInventoryActionFrame [itemA, itemB, folder]
      actionA = inventoryActionId frame (InventoryItemAction uuidA)
      actionB = inventoryActionId frame (InventoryItemAction uuidB)
      folderAction = inventoryActionId frame (InventoryFolderAction folderId)
  gateAssert "inventory.identity.seeded-old-collision"
    (uuidA /= uuidB && oldBucket uuidA == oldBucket uuidB)
  gateAssert "inventory.identity.injective-item-actions"
    (actionA /= Nothing && actionB /= Nothing && actionA /= actionB)
  gateAssert "inventory.identity.exact-item-roundtrip"
    ((actionA >>= lookupInventoryAction frame) == Just (InventoryItemAction uuidA))
  gateAssert "inventory.identity.exact-second-item-roundtrip"
    ((actionB >>= lookupInventoryAction frame) == Just (InventoryItemAction uuidB))
  gateAssert "inventory.identity.exact-folder-roundtrip"
    ((folderAction >>= lookupInventoryAction frame) == Just (InventoryFolderAction folderId))
  gateAssert "inventory.identity.clean-registration" (null errors)

  let (duplicateFrame, duplicateErrors) = buildInventoryActionFrame [itemA, itemA]
  gateAssert "inventory.identity.duplicate-target-rejected"
    (inventoryActionFrameSize duplicateFrame == 1
      && case duplicateErrors of
           [DuplicateInventoryActionTarget{}] -> True
           _ -> False)
  case registerInventoryActionAt
         (fromIntegral WidgetIds.invItemBase)
         (InventoryItemAction uuidA)
         emptyInventoryActionFrame of
    Left _ -> gateAssert "inventory.identity.first-registration" False
    Right firstFrame ->
      gateAssert "inventory.identity.duplicate-id-rejected"
        (case registerInventoryActionAt
                (fromIntegral WidgetIds.invItemBase)
                (InventoryItemAction uuidB)
                firstFrame of
           Left DuplicateInventoryActionId{} -> True
           _ -> False)

  handlerSource <- readFile (root </> "src" </> "Viewer" </> "InventoryHandler.hs")
  panelsSource <- readFile (root </> "src" </> "Viewer" </> "GUI" </> "Panels.hs")
  gateAssert "inventory.identity.legacy-mod5000-handler-removed"
    (not ("mod` 5000" `isInfixOf` handlerSource)
      && not ("mod 5000" `isInfixOf` handlerSource))
  gateAssert "inventory.identity.legacy-mod5000-renderer-removed"
    (not ("mod` 5000" `isInfixOf` panelsSource)
      && not ("mod 5000" `isInfixOf` panelsSource))
  putStrLn $ "INVENTORY_IDENTITY PASS old_bucket=" ++ show (oldBucket uuidA)
    ++ " exact_actions=3 duplicate_target=REJECT duplicate_id=REJECT"

inventoryProjectionFixture :: IO ()
inventoryProjectionFixture = do
  let targetId = "10000000-0000-0000-0000-000000000001"
      linkId = "20000000-0000-0000-0000-000000000001"
      brokenTargetId = "10000000-0000-0000-0000-000000009999"
      brokenLinkId = "20000000-0000-0000-0000-000000009999"
      staleId = "10000000-0000-0000-0000-000000008888"
      unsupportedId = "10000000-0000-0000-0000-000000007777"
      target = fixtureItem "Target Object" targetId 6 6 fixtureNullUuid
      link = fixtureItem "Stored COF Link" linkId 24 6 targetId
      broken = fixtureItem "Lost Target" brokenLinkId 24 6 brokenTargetId
      stale = fixtureItem "Stale Pending" staleId 6 6 fixtureNullUuid
      unsupported = fixtureItem "Texture" unsupportedId 0 0 fixtureNullUuid
      rawNodes = Map.singleton "root" [target, link, broken, stale, unsupported]
      rawCount = sum (map length (Map.elems rawNodes))
      index = buildInventoryIndex rawNodes
      projected = projectInventoryEntry index link
      projectedBroken = projectInventoryEntry index broken
      projectedCount = length [projectInventoryEntry index entry
                              | entry <- concat (Map.elems rawNodes)]
  gateAssert "inventory.projection.ordinary-link-target-decoration"
    (pirRecordId projected == linkId
      && pirBaseId projected == targetId
      && pirName projected == "Target Object"
      && pirSemantics projected == ProjectedItemSemantics 6 6
      && pirLink projected == ResolvedItemLink linkId targetId)
  gateAssert "inventory.projection.broken-link-explicit"
    (pirName projectedBroken == "Lost Target"
      && pirSemantics projectedBroken == ProjectedBrokenLinkSemantics
      && pirLink projectedBroken == BrokenItemLink brokenLinkId brokenTargetId)
  gateAssert "inventory.projection.raw-records-preserved"
    (rawCount == 5 && projectedCount == rawCount
      && Map.lookup "root" rawNodes == Just [target, link, broken, stale, unsupported])

  let pending = markWornPending index link emptyWornState
      pendingEntries = wornStateEntries pending
  gateAssert "inventory.worn.pending-canonical-base"
    (case pendingEntries of
       [entry] -> wisBaseItemId entry == targetId
               && Set.null (wisSourceLinks entry)
               && wisKind entry == WornObject
               && wisStatus entry == WornPending
       _ -> False)

  let beforeSnapshot = markWornPending index stale pending
      reconciled = reconcileCofSnapshot index [link, target, unsupported]
      wornRows = projectWornRows index reconciled
  gateAssert "inventory.worn.snapshot-replaces-stale"
    (wornStateSize beforeSnapshot == 2
      && Set.member staleId (wornStateBaseIds beforeSnapshot)
      && Set.notMember staleId (wornStateBaseIds reconciled))
  gateAssert "inventory.worn.link-target-coalesced"
    (wornStateSize reconciled == 1
      && length wornRows == 1
      && map wrBaseItemId wornRows == [targetId]
      && null (duplicates (map wrBaseItemId wornRows)))
  gateAssert "inventory.worn.authoritative-source-link-retained"
    (wornSourceLinks reconciled targetId == Set.singleton linkId
      && case wornStateEntries reconciled of
           [entry] -> wisStatus entry == WornConfirmed && wisKind entry == WornObject
           _ -> False)
  gateAssert "inventory.worn.type-filtered"
    (Set.notMember unsupportedId (wornStateBaseIds reconciled))
  let brokenWornRows = projectWornRows index (reconcileCofSnapshot index [broken])
  gateAssert "inventory.worn.broken-link-explicit"
    (case brokenWornRows of
       [row] -> wrBaseItemId row == brokenTargetId
             && wrResolution row == WornBrokenSourceLink brokenLinkId
             && "[broken link]" `isInfixOf` wrName row
       _ -> False)
  putStrLn "INVENTORY_PROJECTION PASS ordinary_link=DECORATED broken=EXPLICIT raw=PRESERVED worn_link_target_rows=1 stale=0"

inventoryReplaySmokeFixture :: IO ()
inventoryReplaySmokeFixture = do
  let targetEntries =
        [ fixtureItem ("COF target " ++ show i) (fixtureUuid '1' i) 6 6 fixtureNullUuid
        | i <- [1 .. 49]
        ]
      cofEntries =
        [ fixtureItem ("COF link " ++ show i) (fixtureUuid '2' i) 24 6 (fixtureUuid '1' i)
        | i <- [1 .. 49]
        ]
      nodes = Map.fromList [("inventory", targetEntries), ("cof", cofEntries)]
      index = buildInventoryIndex nodes
      expectedBases = Set.fromList (map ieItemId targetEntries)
      snapshotState = reconcileCofSnapshot index cofEntries
      snapshotRows = projectWornRows index snapshotState
      duplicateCount = length (duplicates (map wrBaseItemId snapshotRows))
  gateAssert "inventory.replay-smoke.cof49-canonical-count"
    (length cofEntries == 49
      && wornStateSize snapshotState == 49
      && wornStateBaseIds snapshotState == expectedBases)
  gateAssert "inventory.replay-smoke.worn-render-no-duplicates"
    (length snapshotRows == 49 && duplicateCount == 0)

  -- Exercise the IORef boundary with concurrent pending observations and full
  -- authoritative snapshot swaps. Every terminal result must be one of the two
  -- linearized states (49 confirmed, or those 49 plus one pending); a final
  -- snapshot must converge exactly to the 49-record source of truth.
  let pendingId = "10000000-0000-0000-0000-000000009000"
      pendingEntry = fixtureItem "Concurrent pending" pendingId 6 6 fixtureNullUuid
  inv <- newInventoryState
  writeIORef (invNodes inv) (Map.insert "pending" [pendingEntry] nodes)
  (_, initialCount) <- guiApplyCofSnapshot inv cofEntries
  gateAssert "inventory.concurrency.initial-snapshot" (initialCount == 49)
  completions <- forM [1 .. 64 :: Int] $ \writer -> do
    done <- newEmptyMVar
    _ <- forkIO $ do
      if even writer
        then guiMarkWorn inv pendingId
        else do
          _ <- guiApplyCofSnapshot inv cofEntries
          pure ()
      putMVar done ()
    pure done
  mapM_ takeMVar completions
  racedState <- readIORef (invWornState inv)
  gateAssert "inventory.concurrency.linearized-terminal-state"
    (expectedBases `Set.isSubsetOf` wornStateBaseIds racedState
      && wornStateSize racedState `elem` [49, 50])
  (_, convergedCount) <- guiApplyCofSnapshot inv cofEntries
  converged <- readIORef (invWornState inv)
  let convergedRows = projectWornRows index converged
  gateAssert "inventory.concurrency.authoritative-reconvergence"
    (convergedCount == 49
      && wornStateBaseIds converged == expectedBases
      && length convergedRows == 49
      && null (duplicates (map wrBaseItemId convergedRows)))
  putStrLn $ "INVENTORY_REPLAY_SMOKE PASS source=live-transcript-count"
    ++ " cof_records=49 canonical=49 worn_rows=49 duplicates=" ++ show duplicateCount
  putStrLn "INVENTORY_CONCURRENCY PASS writers=64 terminal=49-or-50 converged=49"

fixtureItem :: String -> String -> Int -> Int -> String -> InvEntry
fixtureItem name itemId assetType invType assetId = InvEntryItem
  { ieName = name
  , ieItemId = itemId
  , ieAssetType = assetType
  , ieInvType = invType
  , ieAssetId = assetId
  , ieDesc = ""
  , ieCreatorId = fixtureNullUuid
  , iePermOwner = 0
  , iePermNext = 0
  , ieCreatedAt = 0
  , ieLastOwnerId = ""
  , ieFlags = 0
  }

fixtureUuid :: Char -> Int -> String
fixtureUuid namespace value =
  namespace : "0000000-0000-0000-0000-" ++ replicate (12 - length digits) '0' ++ digits
  where
    digits = show value

fixtureNullUuid :: String
fixtureNullUuid = "00000000-0000-0000-0000-000000000000"


-- Login-menu / launch-classifier suite -------------------------------------

data MenuMatrixCase = MenuMatrixCase
  { mmName :: !String
  , mmArgs :: ![String]
  , mmEnvironment :: ![(String, String)]
  , mmExpected :: !(Either LaunchError LaunchDisposition)
  }

loginMenuSuite :: FilePath -> IO ()
loginMenuSuite root = withFreshDirectory "login-menu" $ \directory -> do
  let legacyFixture = directory </> "legacy.txt"
      storeDirectory = directory </> "login_profiles"
      storeFixture = storeDirectory </> "creds.txt"
      validProfile = LoginProfile
        { lpId = "owner-main"
        , lpLabel = "Main account"
        , lpFirst = "Fixture"
        , lpLast = "Resident"
        , lpPassword = "fixture-secret-not-logged"
        , lpMfaTrusted = Nothing
        }
      validStore = LoginProfileStore
        { lpsSchema = loginProfileSchema
        , lpsLastUsed = Just (LastUsedProfile "owner-main")
        , lpsProfiles = [validProfile]
        }
      legacyResolved = ResolvedCredentials
        (CredentialFields "Legacy" "Resident" "fixture-legacy-secret")
        (OriginLegacy legacyFixture)
      menuModel = initialLoginMenuModel 1920 1080 0
        (Right validStore) (Right legacyResolved) (gateKeyring OAuthRuntimeReady)
      autoTpNames =
        [ "OPENGIRL_AUTO_TP"
        , "OPENGIRL_AUTO_TP_MAX"
        , "OPENGIRL_AUTO_TP_INTERVAL"
        , "OPENGIRL_AUTO_TP_DESTS"
        , "OPENGIRL_AUTO_TP_FORCE_HANDLE"
        , "OPENGIRL_AUTO_TP_FORCE_X"
        , "OPENGIRL_AUTO_TP_FORCE_Y"
        , "OPENGIRL_AUTO_TP_FORCE_Z"
        ]
      autoTpCases =
        [ MenuMatrixCase (name ++ "=" ++ value) [] [(name, value)]
            (Right DirectLegacy)
        | name <- autoTpNames
        , value <- ["1", "0", ""]
        ]
      malformedAutomatedProfile = MenuMatrixCase
        "automated-malformed-profile-env" []
        [ ("OPENGIRL_LOGIN_PROFILE", "not a stable id")
        , ("OPENGIRL_NONINTERACTIVE", "1")
        ]
        (Left InvalidLoginProfileEnvironment)
      readableMatrix =
        [ MenuMatrixCase "plain-readable-legacy" [] [] (Right DirectLegacy)
        , MenuMatrixCase "plain-perf-baseline" [] [("OPENGIRL_PERF_LOG", "1")]
            (Right DirectLegacy)
        , MenuMatrixCase "plain-os-env-ignored" []
            [("Path", "fixture"), ("TEMP", directory), ("OPENGIRL_PERF_LOG", "1")]
            (Right DirectLegacy)
        , MenuMatrixCase "launcher-launch-bat-plain" [] []
            (Right DirectLegacy)
        , MenuMatrixCase "replay-mode" ["--replay-mode"] [] (Right ReplayNoCredentials)
        , MenuMatrixCase "replay-test-mode" ["--replay-test-mode"] [] (Right ReplayNoCredentials)
        , MenuMatrixCase "agent-launcher-args"
            ["--replay-mode", "--replay-capture", "fixture.nrpcap"] []
            (Right ReplayNoCredentials)
        , MenuMatrixCase "tp-resume" ["--tp-resume"] [] (Right ResumeNoCredentials)
        , MenuMatrixCase "audio-worker" ["--audio-worker"] []
            (Right (ExistingEarlyExit AudioWorkerExit))
        , MenuMatrixCase "texture-worker" ["--texture-worker"] []
            (Right (ExistingEarlyExit TextureWorkerExit))
        , MenuMatrixCase "smoke-test" ["--smoke-test"] []
            (Right (ExistingEarlyExit SmokeTestExit))
        , MenuMatrixCase "explicit-creds" [] [("OPENGIRL_CREDS", legacyFixture)]
            (Right (DirectCredentialFile legacyFixture))
        , MenuMatrixCase "explicit-creds-empty" [] [("OPENGIRL_CREDS", "")]
            (Right (DirectCredentialFile ""))
        , MenuMatrixCase "future-auto-tp" [] [("OPENGIRL_AUTO_TP_FUTURE", "0")]
            (Right DirectLegacy)
        , MenuMatrixCase "start-loc" [] [("START_LOC", "last")]
            (Right DirectLegacy)
        , MenuMatrixCase "launcher-staged-build-live" []
            [ ("DRAW_DIST", "128")
            , ("START_LOC", "last")
            , ("OPENGIRL_PERF_LOG", "1")
            , ("OPENGIRL_PERF_LOG_GATE", "120")
            , ("OPENGIRL_AV_BUDGET", "30")
            ]
            (Right DirectLegacy)
        , MenuMatrixCase "draw-dist" [] [("DRAW_DIST", "128")]
            (Right DirectLegacy)
        , MenuMatrixCase "ghcrts" [] [("GHCRTS", "-A64m")]
            (Right DirectLegacy)
        , MenuMatrixCase "testcam" [] [("TESTCAM_YAW", "0")]
            (Right DirectLegacy)
        , MenuMatrixCase "netcapture" [] [("OPENGIRL_NETCAPTURE_PATH", "fixture")]
            (Right DirectLegacy)
        , MenuMatrixCase "scout" [] [("OPENGIRL_SCOUT", "0")]
            (Right DirectLegacy)
        , MenuMatrixCase "test-camera" ["--test-camera"] [] (Right DirectLegacy)
        , MenuMatrixCase "test-mode" ["--test-mode"] [] (Right DirectLegacy)
        , MenuMatrixCase "unknown-argv" ["--future-automation"] [] (Right DirectLegacy)
        , MenuMatrixCase "noninteractive" [] [("OPENGIRL_NONINTERACTIVE", "1")]
            (Right DirectLegacy)
        , MenuMatrixCase "perf-nonbaseline" [] [("OPENGIRL_PERF_LOG", "0")]
            (Right DirectLegacy)
        , MenuMatrixCase "unknown-opengirl-env" [] [("OPENGIRL_FUTURE", "")]
            (Right DirectLegacy)
        , MenuMatrixCase "named-profile-argv" ["--login-profile", "owner-main"] []
            (Right (DirectProfile "owner-main"))
        , MenuMatrixCase "named-profile-env" []
            [("OPENGIRL_LOGIN_PROFILE", "owner-main")]
            (Right (DirectProfile "owner-main"))
        , malformedAutomatedProfile
        , MenuMatrixCase "named-profile-missing-arg" ["--login-profile"] []
            (Left MissingLoginProfileArgument)
        , MenuMatrixCase "skip-login" ["--skip-login"] [] (Right DirectLastUsed)
        , MenuMatrixCase "legacy-login" ["--legacy-login"] [] (Right DirectLegacy)
        , MenuMatrixCase "case-insensitive-env" [] [("opengirl_auto_tp", "0")]
            (Right DirectLegacy)
        , MenuMatrixCase "precedence-replay-over-creds" ["--replay-mode"]
            [("OPENGIRL_CREDS", legacyFixture)] (Right ReplayNoCredentials)
        , MenuMatrixCase "precedence-creds-over-profile" ["--login-profile", "owner-main"]
            [("OPENGIRL_CREDS", legacyFixture)]
            (Right (DirectCredentialFile legacyFixture))
        , MenuMatrixCase "precedence-argv-profile-over-env"
            ["--login-profile", "owner-main"] [("OPENGIRL_LOGIN_PROFILE", "other")]
            (Right (DirectProfile "owner-main"))
        , MenuMatrixCase "precedence-profile-over-auto"
            ["--login-profile", "owner-main"] [("OPENGIRL_AUTO_TP", "0")]
            (Right (DirectProfile "owner-main"))
        , MenuMatrixCase "precedence-legacy-over-skip"
            ["--skip-login", "--legacy-login"] [] (Right DirectLegacy)
        ] ++ autoTpCases
      unavailableMatrix =
        [ MenuMatrixCase "plain-no-legacy-anywhere" [] []
            (Right InteractiveMenu)
        , MenuMatrixCase "plain-passive-feature-no-legacy" []
            [("OPENGIRL_SKSUBLIST_STABLE", "0")]
            (Right InteractiveMenu)
        , MenuMatrixCase "automated-no-legacy" []
            [("OPENGIRL_NONINTERACTIVE", "1")]
            (Left AutomatedLegacyCredentialsUnavailable)
        , MenuMatrixCase "legacy-selector-no-legacy" ["--legacy-login"] []
            (Left AutomatedLegacyCredentialsUnavailable)
          -- [RECKIT] the record kit's RECORD HERE.cmd environment, no card: a person
          -- at the chooser.  The recorder's path beside a real marker still refuses.
        , MenuMatrixCase "record-kit-env-no-legacy" []
            [ ("START_LOC", "last")
            , ("OPENGIRL_CACHE_CAP_GB", "20")
            , ("OPENGIRL_NETCAPTURE_PATH", "fixture")
            ]
            (Right InteractiveMenu)
        , MenuMatrixCase "record-path-noninteractive-no-legacy" []
            [ ("OPENGIRL_NETCAPTURE_PATH", "fixture")
            , ("OPENGIRL_NONINTERACTIVE", "1")
            ]
            (Left AutomatedLegacyCredentialsUnavailable)
        ]
      matrix =
        [(LegacyCredentialsReadable, matrixCase) | matrixCase <- readableMatrix]
        ++ [(LegacyCredentialsUnavailable, matrixCase) | matrixCase <- unavailableMatrix]

  BSC.writeFile legacyFixture "Legacy\nResident\nfixture-legacy-secret\nignored-fourth\n"
  forM_ matrix (runMenuMatrixCase menuModel)
  assertMalformedDirectiveExit menuModel malformedAutomatedProfile
  assertAutomatedMissingLegacyExit menuModel
  gateAssert "menu renderer exposed a plaintext fixture secret"
    (not ("fixture-secret" `isInfixOf` show
      (renderPreSession (Right InteractiveMenu) menuModel)))
  runMenuNegativeControls menuModel
  let tileIds = oauthProviderWidgetIds
      renderedIds = loginMenuWidgetIds
        (renderPreSession (Right InteractiveMenu) menuModel)
  gateAssert "OAuth provider tile IDs were missing or duplicated"
    (tileIds == [60400, 60401, 60402] && length tileIds == length (Set.fromList tileIds))
  gateAssert "OAuth provider tile escaped login-menu ID range"
    (all isLoginMenuWidgetId tileIds)
  gateAssert "OAuth provider tile was not rendered on the chooser"
    (60400 `elem` renderedIds)
  -- [ELLIE-CLOSED] 2026-12-21: Anthropic's is not offered yet: one grey line, no button
  gateAssert "the Anthropic tile still had a button, or did not say why"
    (60401 `notElem` renderedIds
      && loginMenuActionForEvent menuModel (ButtonClicked 60401) == Nothing
      && "not available in OpenGirl yet" `isInfixOf`
           show (renderPreSession (Right InteractiveMenu) menuModel))
  -- the shipped preset must be a provider that works here: never a closed one
  shippedRoster <- loadEllieProviderFile (root </> "ellie-providers.json")
  gateAssert "the shipped Ellie preset is missing, or points at a closed provider"
    (case shippedRoster of
      Right file -> [ providerKindClosed (epcProvider config)
                    | (name, config) <- epfProviders file, name == epfActive file ] == [Nothing]
      Left _ -> False)
  gateAssert "the shipped Ellie file names a fixed Codex model"
    (case shippedRoster of
      Right file -> [ epcModel config | (name, config) <- epfProviders file, name == "codex" ] == ["auto"]
      Left _ -> False)
  -- [ELLIE-CLOSED] 2026-12-21: Google ended this sign-in, so its tile is one grey line, no button
  gateAssert "the ended Google sign-in still had a button, or did not say why"
    (60402 `notElem` renderedIds
      && loginMenuActionForEvent menuModel (ButtonClicked 60402) == Nothing
      && "Google - sign-in ended for personal accounts" `isInfixOf`
           show (renderPreSession (Right InteractiveMenu) menuModel))
  gateAssert "ChatGPT OAuth tile action was not wired"
    (loginMenuActionForEvent menuModel (ButtonClicked 60400)
      == Just (LaunchOAuthSetup ChatGPTOAuth))
  let missingRuntimeReason =
        "Ellie runtime not installed (Node.js and Codex CLI required)."
      missingRuntimeModel = menuModel
        { lmOAuthRuntime = gateKeyring (OAuthRuntimeMissing missingRuntimeReason) }
      missingRuntimeCommands = renderPreSession
        (Right InteractiveMenu) missingRuntimeModel
      missingRuntimeWitness = show missingRuntimeCommands
  gateAssert "missing Ellie runtime tile still accepted clicks"
    (60400 `notElem` loginMenuWidgetIds missingRuntimeCommands
      && loginMenuActionForEvent missingRuntimeModel (ButtonClicked 60400) == Nothing)
  -- 2026-11-04 (Envy, friends' kit): Ellie is optional, so the login screen shows
  -- each missing tile as "- unavailable" plus ONE muted note under the keyring; the
  -- classifier's reason stays for tooling and is no longer printed on the screen.
  let ellieOptionalNote = "Ellie is optional. You can set her up after you log in: open her window."
      noteCount witness = length (filter (ellieOptionalNote `isPrefixOf`) (tails witness))
      readyRuntimeWitness = show (renderPreSession (Right InteractiveMenu)
        menuModel { lmOAuthRuntime = gateKeyring OAuthRuntimeReady })
  gateAssert "missing Ellie runtime was not shown as unavailable with ONE optional note"
    ("ChatGPT - unavailable" `isInfixOf` missingRuntimeWitness
      && noteCount missingRuntimeWitness == 1
      && not (T.unpack missingRuntimeReason `isInfixOf` missingRuntimeWitness))
  gateAssert "Ellie optional note shown while every runtime was ready"
    (noteCount readyRuntimeWitness == 0)
  gateAssert "Ellie runtime classifier did not require both Node.js and Codex"
    (classifyOAuthRuntime Nothing Nothing == OAuthRuntimeMissing missingRuntimeReason
      && not (oauthRuntimeReady (classifyOAuthRuntime Nothing (Just "codex")))
      && not (oauthRuntimeReady (classifyOAuthRuntime (Just "node") Nothing))
      && oauthRuntimeReady (classifyOAuthRuntime (Just "node") (Just "codex")))
  loginScreenAcceptanceSuite validProfile validStore legacyFixture
  profileStoreSuite storeFixture legacyFixture validProfile validStore
  adminOwnedStoreSuite directory
  legacySearchSuite directory validStore
  kitLaunchSmoke directory
  startLocationFixture
  loginPasswordFixture
  loginSecondTryFixture
  loginFailureRetrySuite directory validStore
  assertLoginMenuStaticAuthority root
  putStrLn $ "LOGIN_MENU_MATRIX PASS rows=" ++ show (length matrix)
    ++ " off=" ++ show (length (filter ((/= Right InteractiveMenu) . mmExpected . snd) matrix))
    ++ " positive=" ++ show (length (filter ((== Right InteractiveMenu) . mmExpected . snd) matrix))
    ++ " viewers=0"

-- | A refused password must cost the person a second try, not the process.
-- The retry is gated on exactly one thing -- the chooser's handoff marker --
-- so this suite pins both halves: that a human launch reopens the menu, and
-- that every unattended shape still dies where it died before.
loginFailureRetrySuite :: FilePath -> LoginProfileStore -> IO ()
loginFailureRetrySuite directory validStore = do
  let marked args = args ++ [loginMenuHandoffFlag]
      retryCases =
        [ ("menu-profile", DirectProfile "owner-main",
            marked ["--login-profile", "owner-main"])
        , ("menu-legacy", DirectLegacy, marked ["--legacy-login"])
        , ("menu-last-used", DirectLastUsed, marked ["--skip-login"])
        ]
      terminalCases =
        [ ("launcher-profile", DirectProfile "owner-main",
            ["--login-profile", "owner-main"])
        , ("launcher-legacy", DirectLegacy, ["--legacy-login"])
        , ("launcher-skip-login", DirectLastUsed, ["--skip-login"])
        , ("plain-legacy", DirectLegacy, [])
        , ("explicit-creds-file", DirectCredentialFile "fixture.txt", [])
        , ("replay", ReplayNoCredentials, ["--replay-mode"])
        , ("resume", ResumeNoCredentials, ["--tp-resume"])
        , ("smoke", ExistingEarlyExit SmokeTestExit, ["--smoke-test"])
        -- The marker alone never rescues a source the chooser did not pick.
        , ("marked-replay", ReplayNoCredentials, marked ["--replay-mode"])
        , ("marked-explicit-file", DirectCredentialFile "fixture.txt",
            marked [])
        ]
  forM_ retryCases $ \(label, disposition, args) ->
    gateAssert ("human login refusal did not reopen the chooser: " ++ label)
      (loginFailureResponse disposition args == ReturnToLoginMenu)
  forM_ terminalCases $ \(label, disposition, args) ->
    gateAssert ("unattended login refusal stopped being terminal: " ++ label)
      (loginFailureResponse disposition args == TerminalLoginFailure)
  gateAssert "retry exit status collides with success, failure, or refusal"
    (loginRetryExitStatus `notElem` [0, 1, 2])
  -- The marker is inert for classification: it rides along beside the selector
  -- the chooser picked, it never decides anything itself.  (It is only ever
  -- spawned WITH a selector, which is why the empty argv is not a row here --
  -- a bare marker would look like any other unattended argument.)
  forM_ [["--legacy-login"], ["--login-profile", "owner-main"], ["--skip-login"]] $
    \args -> forM_ [LegacyCredentialsReadable, LegacyCredentialsUnavailable] $
      \availability -> gateAssert
        ("handoff marker changed the launch disposition: " ++ show args)
        (resolveLaunchDisposition availability args []
          == resolveLaunchDisposition availability (marked args) [])

  -- The note is the only channel between the two processes; it must survive a
  -- round trip, carry no secret, and never outlive the retry it explains.
  let notePath = directory </> "login_profiles" </> "retry-note.txt"
      noticeText = "Sorry! We couldn't log you in.\r\nCheck your password."
  writeLoginFailureNote notePath (RejectedProfile "owner-main") (T.pack noticeText)
  noteBytes <- BS.readFile notePath
  gateAssert "login-failure note leaked a newline into its parsed shape"
    (length (BSC.lines noteBytes) == 2)
  firstRead <- takeLoginFailureNote notePath
  secondRead <- takeLoginFailureNote notePath
  gateAssert "login-failure note lost its source or message"
    (fmap lfnSource firstRead == Just (RejectedProfile "owner-main")
      && fmap lfnMessage firstRead
        == Just "Sorry! We couldn't log you in. Check your password.")
  gateAssert "login-failure note survived the retry it explained"
    (secondRead == Nothing)
  writeLoginFailureNote notePath RejectedLegacy "creds.txt was refused."
  legacyRead <- takeLoginFailureNote notePath
  gateAssert "legacy login-failure note lost its source"
    (fmap lfnSource legacyRead == Just RejectedLegacy)

  -- A rejected secret must lose its one-click fast path, and only its own.
  let retireDirectory = directory </> "retire"
      retireStore = retireDirectory </> "creds.txt"
  createDirectoryIfMissing True retireDirectory
  _ <- writeProfileStore retireStore validStore
  otherCleared <- clearLastUsedOrigin retireStore (OriginProfile "someone-else")
  keptStore <- loadProfileStore retireStore
  gateAssert "retiring another account's fast path disturbed last_used"
    (isRight otherCleared
      && fmap lpsLastUsed keptStore == Right (Just (LastUsedProfile "owner-main")))
  rejectedCleared <- clearLastUsedOrigin retireStore (OriginProfile "owner-main")
  retiredStore <- loadProfileStore retireStore
  gateAssert "a rejected account kept its one-click fast path"
    (isRight rejectedCleared && fmap lpsLastUsed retiredStore == Right Nothing)
  gateAssert "retiring the fast path removed the account itself"
    (fmap (map lpId . lpsProfiles) retiredStore
      == Right (map lpId (lpsProfiles validStore)))

  -- The person has to be able to read what happened, in red, above the fields.
  let bannerModel = withLoginFailure (T.pack (renderLoginFailure (LoginDenied "key" wrongPasswordReply)))
        (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady))
      wrongPasswordReply = "Sorry! We couldn't log you in.\nPlease check to make sure you entered the right\n    * Username (like bobsmith12 or steller.sunshine)\n    * Password"
      bannerWitness = show (renderLoginMenu bannerModel)
      -- The closing paren of `show (` was missing on perf-integration-2026-09-14
      -- @55fa8aa7, so the WHOLE m31-gate-phase01 suite failed to parse and no
      -- gate on that branch could ever have run. Restored 2026-09-14 by the
      -- corner-drag rung, which needed the suite to build. (Pre-existing; not a
      -- behaviour change — `bannerModel` two lines up shows the intended shape.)
      quietWitness = show (renderLoginMenu
        (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)))
  gateAssert "refusal banner did not reach the login screen"
    ("LOGIN FAILED" `isInfixOf` bannerWitness
      && "Sorry! We couldn't log you in." `isInfixOf` bannerWitness)
  gateAssert "refusal banner appeared without a refusal"
    (not ("LOGIN FAILED" `isInfixOf` quietWitness))
  -- [SUITE] MENU_SPEC_r1 :22-23: `--suite` with no readable menu = one muted line beside the release line on the
  -- normal launch screen, never the red refusal banner; a launch without --suite shows no such line.
  let suiteNoteWitness = show (renderLoginMenu (withLaunchNote "Start the Suite with Suite.bat"
        (withVersionLabel "OpenGirl gate 0.0.0.0" (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)))))
  gateAssert "suite no-menu note did not reach the launch screen, or came as the red banner"
    ("Start the Suite with Suite.bat" `isInfixOf` suiteNoteWitness
      && "OpenGirl gate 0.0.0.0" `isInfixOf` suiteNoteWitness
      && not ("LOGIN FAILED" `isInfixOf` suiteNoteWitness))
  gateAssert "suite no-menu note appeared without --suite"
    (not ("Start the Suite" `isInfixOf` quietWitness))
  -- [LOGIN-STORE] The editor's texts with a sealed store.  A refused password
  -- keeps today's two hints; an unreadable saved password drops both (its
  -- note already says "Type it again."); the "saved on this PC" line no
  -- longer says the password is unencrypted.
  let editorOf model = show (renderLoginMenu
        model { lmScreen = AccountEditor (EditAccount "owner-main") })
      refusedEditor = editorOf bannerModel
      unreadableEditor = editorOf (withLoginFailure
        (T.pack (renderCredentialError (CredentialSecretUnreadable "owner-main")))
        (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)))
  gateAssert "refused-password editor lost its hints"
    (passwordRefusedAdvice `isInfixOf` refusedEditor
      && "Leaving it blank retries the one that was refused." `isInfixOf` refusedEditor)
  gateAssert "unreadable-password editor shows refused-password hints"
    ("be read by this Windows user. Type it again." `isInfixOf` unreadableEditor
      && "Type the password again." `isInfixOf` unreadableEditor
      && not (passwordRefusedAdvice `isInfixOf` unreadableEditor)
      && not ("Leaving it blank" `isInfixOf` unreadableEditor))
  gateAssert "editor still calls the saved password unencrypted"
    ("locked to your Windows account." `isInfixOf` refusedEditor
      && not ("unencrypted" `isInfixOf` refusedEditor)
      && not ("unencrypted" `isInfixOf` unreadableEditor))
  -- [LOGIN-TEXT] 2026-12-22: each failure says what happened and what to do, in one or two
  -- plain sentences.  Only a refused password talks about the password; no exception text.
  let noNetwork = "HTTP 1: HttpExceptionRequest Request {\n  host                 = \"login.agni.lindenlab.com\"\n  responseTimeout      = ResponseTimeoutMicro 90000000\n}\n (ConnectionFailure Network.Socket.getAddrInfo: does not exist)"
      slowServer = "HTTP 1: HttpExceptionRequest Request {\n  host                 = \"login.agni.lindenlab.com\"\n  responseTimeout      = ResponseTimeoutMicro 90000000\n}\n ResponseTimeout"
      failureTexts =
        [ ("no-network", LoginHttpError noNetwork, "OpenGirl could not reach the login server. Check your internet connection, then try again.")
        , ("slow-server", LoginHttpError slowServer, "The login server did not answer in time. Check your internet connection, or try again in a minute.")
        , ("our-deadline", LoginHttpError "HTTP exception: user error (waitForResponse: timed out after 100 seconds)", "The login server did not answer in time. Check your internet connection, or try again in a minute.")
        , ("server-503", LoginHttpError "HTTP 503: Service Unavailable", "The login server has a problem right now (HTTP 503). Try again in a few minutes.")
        , ("empty-reply", LoginHttpError "Empty response body", "The login server sent an empty reply. Try again in a few minutes.")
        , ("logging-out", LoginDenied "presence" "The system is logging you out right now.\nPlease wait a minute before you try logging in again.\n", "The system is logging you out right now. Please wait a minute before you try logging in again.")
        , ("suspended", LoginDenied "disabled" "Your account is not accessible until\n2027-01-01.\n\nContact support.", "Your account is not accessible until 2027-01-01.")
        , ("bullets-cut", LoginDenied "other" "Logins are closed.\nPlease check\n * the status page", "Logins are closed.")
        , ("no-words", LoginDenied "connect" "", "The grid refused this login (connect).")
        ]
  forM_ failureTexts $ \(name, failure, want) -> do
    gateAssert ("login.text." ++ name ++ ": " ++ show (renderLoginFailure failure)) (renderLoginFailure failure == want)
    gateAssert ("login.text." ++ name ++ " blames the password")
      (not (any (`isInfixOf` map toLower (show (renderLoginMenu (withLoginFailure (T.pack (renderLoginFailure failure))
        (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)))))) ["check the password", map toLower passwordRefusedAdvice]))
  gateAssert ("login.text.password: " ++ show (renderLoginFailure (LoginDenied "key" wrongPasswordReply)))
    (renderLoginFailure (LoginDenied "key" wrongPasswordReply) == "Sorry! We couldn't log you in. " ++ passwordRefusedAdvice)
  gateAssert "login.text.no-network-editor calls the saved password refused"
    (not ("the one that was refused" `isInfixOf` editorOf (withLoginFailure (T.pack (renderLoginFailure (LoginHttpError noNetwork)))
      (initialLoginMenuModel 1920 1080 0 (Right validStore)
        (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)))))
  -- [NETLOSS] 2026-12-22: how long a silent connection is held, and what the person is told.
  let quiet = SD.silenceStep Nothing True False
      firstPacketNever = SD.silenceStep (Just 1000) True False (-1)
      noticeRun = go False
        where go _ [] = []
              go w ((busy, age) : rest) = let (w', change) = SD.connectionNoticeStep w busy age in fmap kindOf change : go w' rest
      kindOf change = case change of
        SD.NoticeShow _ -> 'S'
        SD.NoticeBack _ -> 'B'
        SD.NoticeClear  -> 'C'
  gateAssert "netloss.limit is the Second Life Viewer's 100 s" (SD.circuitSilenceSec == 100)
  gateAssert "netloss.30-to-99-seconds must not end the session"
    (all (not . snd) [quiet age 5000 | age <- [0, 30, 45, 99]])
  gateAssert "netloss.100-seconds ends it" (snd (quiet 100 5000))
  gateAssert "netloss.no-first-packet starts its own clock" (quiet (-1) 5000 == (Just 5000, False))
  gateAssert "netloss.no-first-packet ends the session after 100 s"
    (not (snd (firstPacketNever 1099)) && snd (firstPacketNever 1100))
  gateAssert "netloss.a first packet stops that clock" (SD.silenceStep (Just 1000) True False 0 1200 == (Nothing, False))
  gateAssert "netloss.loading, teleport and an unmeasured circuit never count"
    (SD.silenceStep (Just 0) True True (-1) 5000 == (Nothing, False)
      && SD.silenceStep (Just 0) True True 500 5000 == (Nothing, False)
      && SD.silenceStep (Just 0) False False (-1) 5000 == (Nothing, False))
  gateAssert "netloss.one warning, one all-clear"
    (noticeRun [(False, 1), (False, 9), (False, 10), (False, 40), (False, 0), (False, 1)]
      == [Nothing, Nothing, Just 'S', Nothing, Just 'B', Nothing])
  gateAssert "netloss.a teleport clears the warning without a word"
    (noticeRun [(False, 12), (True, 13), (False, 0)] == [Just 'S', Just 'C', Nothing])
  gateAssert "netloss.a region that never sent anything is told too"
    (SD.silentForSec (Just 1000) (-1) 1012 == 12 && SD.silentForSec Nothing (-1) 1012 == -1
      && SD.silentForSec (Just 1000) 3 1012 == 3)
  putStrLn "NETLOSS_LIMIT PASS cases=10"
  -- [TP-REFUSAL-TEXT] the simulator's tokens never reach the screen bare; its sentences do.
  forM_ ["noaccess_tport", "no_host", "NoDestRegion", "invalid_tport", "URBannedFromRegion", "FullRegionTryAgain", "TeleportEntryAccessBlocked"] $ \token ->
    gateAssert ("tp.refusal-text." ++ token ++ ": " ++ show (teleportFailureText token))
      (not (token `isInfixOf` teleportFailureText token) && length (words (teleportFailureText token)) >= 5)
  gateAssert "tp.refusal-text.unknown-token" (teleportFailureText "brand_new_token" == "The teleport did not work (brand_new_token). Try again in a minute.")
  gateAssert "tp.refusal-text.nothing" (map teleportFailureText ["", "unknown"] == replicate 2 "The teleport did not work. Try again in a minute.")
  gateAssert "tp.refusal-text.sentence-kept" (teleportFailureText "Region is closed today." == "Region is closed today.")
  putStrLn "TP_REFUSAL_TEXT PASS cases=10"
  putStrLn ("LOGIN_TEXT PASS cases=" ++ show (length failureTexts + 2))
  putStrLn "LOGIN_STORE_TEXT PASS refused=hints unreadable=no-hints saved-line=locked-to-windows-account"
  gateAssert "starting a new attempt kept the previous refusal on screen"
    (lmLoginFailure (beginProfileLogin bannerModel "owner-main") == Nothing
      && lmLoginFailure (beginLegacyLogin bannerModel) == Nothing)
  putStrLn $ "LOGIN_FAILURE_RETRY PASS retry=" ++ show (length retryCases)
    ++ " terminal=" ++ show (length terminalCases)
    ++ " exit=" ++ show loginRetryExitStatus

loginScreenAcceptanceSuite
  :: LoginProfile
  -> LoginProfileStore
  -> FilePath
  -> IO ()
loginScreenAcceptanceSuite validProfile validStore missingLegacyPath = do
  let missingLegacy = Left (CredentialLegacyNotFound [missingLegacyPath])
      empty1080 = initialLoginMenuModel 1920 1080 0
        (Right emptyProfileStore) missingLegacy (gateKeyring OAuthRuntimeReady)
      empty4k = initialLoginMenuModel 3840 2160 0
        (Right emptyProfileStore) missingLegacy (gateKeyring OAuthRuntimeReady)
      stored1080 = initialLoginMenuModel 1920 1080 0
        (Right validStore) missingLegacy (gateKeyring OAuthRuntimeReady)
      emptyCommands1080 = renderLoginMenu empty1080
      emptyCommands4k = renderLoginMenu empty4k
      storedCommands = renderLoginMenu stored1080
      emptyWitness = show emptyCommands1080
      storedWitness = show storedCommands
      primaryIds =
        [ widgetId
        | ColorButtonSized widgetId label _ _ _ _ _ <- storedCommands
        , label == "Log in as Fixture"
        ]
      transitionCommands = renderLoginMenu (beginProfileLogin stored1080 "owner-main")
      internalIdWitness = concatMap (show . renderLoginMenu)
        [ stored1080 { lmScreen = ManageAccounts }
        , stored1080 { lmScreen = AccountEditor (EditAccount "owner-main") }
        , stored1080 { lmScreen = ConfirmRemove "owner-main" }
        ]

  forM_ [("1080p", emptyCommands1080), ("4k", emptyCommands4k)] $
    \(label, commands) -> do
      gateAssert (label ++ " login screen did not render exactly one menu window")
        (loginMenuWindowCount commands == 1)
      gateAssert (label ++ " login screen lost centered-card layout commands")
        (any isCursorCommand commands && any isRoundedCard commands)
      gateAssert (label ++ " login screen lost explicit typography")
        (any isFontPush commands && PopFont `elem` commands)
      gateAssert (label ++ " login screen lost the account/password/login form")
        (any isAccountInput commands
          && any isPasswordInput commands
          && any isLoginAction commands)

  gateAssert "4K login typography did not scale above 1080p"
    (maximumFontSize emptyCommands4k > 1.5 * maximumFontSize emptyCommands1080)
  gateAssert "first-run screen lost its clear empty form"
    ("Log in to OpenGirl" `isInfixOf` emptyWitness
      && "ACCOUNT NAME" `isInfixOf` emptyWitness
      && "PASSWORD" `isInfixOf` emptyWitness
      && "Log in" `isInfixOf` emptyWitness)
  gateAssert "first-run form exposed fields beyond account and password"
    (formInputIds emptyCommands1080
      == [loginMenuAccountInputId, loginMenuPasswordInputId])
  gateAssert "Enter in the account field did not trigger login"
    (loginMenuActionForEvent empty1080 (TextChanged loginMenuAccountInputId)
      == Just SaveAccountEditor)
  gateAssert "Enter in the password field did not trigger login"
    (loginMenuActionForEvent empty1080 (TextChanged loginMenuPasswordInputId)
      == Just SaveAccountEditor)
  gateAssert "Enter from an unrelated input triggered login"
    (loginMenuActionForEvent empty1080 (TextChanged 1001) == Nothing)
  gateAssert "legacy profile metadata remained visible in the login form"
    (all (`notElemText` emptyWitness)
      ["PROFILE ID", "FIRST NAME", "LAST NAME", "DISPLAY NAME"])
  gateAssert "missing legacy credentials leaked into the first-run headline"
    (not ("LEGACY FILE UNAVAILABLE" `isInfixOf` emptyWitness)
      && not ("credential file was not found" `isInfixOf` emptyWitness)
      && not (missingLegacyPath `isInfixOf` emptyWitness))
  gateAssert "stored-account screen lost its one-click last account"
    (primaryIds == [60001]
      && loginMenuActionForEvent stored1080 (ButtonClicked 60001)
        == Just (SelectProfile "owner-main"))
  gateAssert "stored-account row lost account identity"
    ("Fixture" `T.isInfixOf` T.pack storedWitness
      && not (lpId validProfile `T.isInfixOf` T.pack storedWitness))
  gateAssert "stored-account screen exposed missing legacy diagnostics"
    (not (missingLegacyPath `isInfixOf` storedWitness)
      && not ("LEGACY FILE UNAVAILABLE" `isInfixOf` storedWitness))
  gateAssert "one-click transition lost its selected-account confirmation"
    ("Logging in as" `isInfixOf` show transitionCommands
      && "Fixture" `isInfixOf` show transitionCommands
      && "Saved on this device" `isInfixOf` show transitionCommands
      && not ("owner-main" `isInfixOf` show transitionCommands))
  gateAssert "one-click transition exposed the profile secret"
    (not ("fixture-secret-not-logged" `isInfixOf` show transitionCommands))
  gateAssert "account-management screens surfaced the internal profile key"
    (not ("owner-main" `isInfixOf` internalIdWitness))

  gateAssert "login replay-shot parser lost the offline acceptance states"
    (parseLoginMenuShot ["--login-menu-replay-shot", "empty"]
        == Right (Just LoginShotEmpty)
      && parseLoginMenuShot ["--login-menu-replay-shot", "stored"]
        == Right (Just LoginShotStored)
      && parseLoginMenuShot ["--login-menu-replay-shot", "filled"]
        == Right (Just LoginShotFilled)
      && parseLoginMenuShot ["--login-menu-replay-shot", "login"]
        == Right (Just LoginShotStarting)
      && parseLoginMenuShot ["--login-menu-replay-shot", "login-enter"]
        == Right (Just LoginShotEnterFocus)
      && parseLoginMenuShot ["--login-menu-replay-shot", "tp-offer"]
        == Right (Just LoginShotTeleportOffer)
      && parseLoginMenuShot ["--login-menu-replay-shot", "tp-friends"]
        == Right (Just LoginShotTeleportFriends)
      && parseLoginMenuShot ["--login-menu-replay-shot", "tp-friends-empty"]
        == Right (Just LoginShotTeleportFriendsEmpty)
      && parseLoginMenuShot ["--login-menu-replay-shot", "tp-p2p"]
        == Right (Just LoginShotTeleportP2P)
      && parseLoginMenuShot ["--login-menu-replay-shot", "tp-p2p-empty"]
        == Right (Just LoginShotTeleportP2PEmpty)
      && parseLoginMenuShot ["--login-menu-replay-shot", "oauth-missing"]
        == Right (Just LoginShotOAuthMissing)
      && parseLoginMenuShot ["--login-menu-replay-shot", "mfa"]
        == Right (Just LoginShotMfaCode)
      && parseLoginMenuShot ["--login-menu-replay-shot", "upload", "steps.txt"]
        == Right (Just (LoginShotUpload "steps.txt"))
      && isLeft (parseLoginMenuShot ["--login-menu-replay-shot", "upload"])
      && isLeft (parseLoginMenuShot ["--login-menu-replay-shot", "live"]))
  gateAssert "the steps for the pictures of the upload window are read wrong"
    (UploadShots.readSteps (unlines
        [ "room 0 60 1280 620\r", "", "# a remark", " open C:\\my models\\tree.glb ", "rest", "click 14031", "wait 0.5", "shot tree_1" ])
        == Right [ UploadShots.Room 0 60 1280 620, UploadShots.Open "C:\\my models\\tree.glb", UploadShots.Rest
                 , UploadShots.Click 14031, UploadShots.Wait 0.5, UploadShots.Shot "tree_1" ]
      && all (isLeft . UploadShots.readSteps)
        [ "walk", "open", "rest 2", "click 5", "shot a/b", "theme 3", "scale NaN", "wait -1", "room 0 0 0 0" ])

  let rawTypes = map (crType . cmdToRaw)
        [ SetCursorPos 10 20
        , PushFont 30 True
        , PopFont
        , ColorButtonSized 60001 "Test" 0.8 0.2 0.5 300 50
        , DrawRectFilledRounded 1 2 3 4 0.1 0.2 0.3 18
        , Spacer 10
        ]
  gateAssert "login UI command enum contract drifted"
    (rawTypes ==
      [ uiSetCursorPos, uiPushFont, uiPopFont, uiColorButtonSized
      , uiDrawRectFilledRounded, uiSpacer
      ])
  let sizedButtonRaw = cmdToRaw (ButtonSized 60003 "Manage" 320 48)
  gateAssert "sized login button lost its opt-in UI_BUTTON wire encoding"
    (crType sizedButtonRaw == uiButton
      && crF sizedButtonRaw == (2, 320, 48, 0))
  putStrLn "LOGIN_SCREEN_ACCEPTANCE PASS empty=PASS filled=PASS stored=PASS oauth_missing=VISIBLE account_password_only=PASS 1080p=PASS 4k=PASS"
  where
    isCursorCommand SetCursorPos{} = True
    isCursorCommand _ = False
    isRoundedCard DrawRectFilledRounded{} = True
    isRoundedCard _ = False
    isFontPush PushFont{} = True
    isFontPush _ = False
    isAccountInput (InputTextPersist widgetId label _) =
      widgetId == loginMenuAccountInputId && label == "Account name"
    isAccountInput _ = False
    isPasswordInput (InputPassword widgetId label _) =
      widgetId == loginMenuPasswordInputId && label == "Password"
    isPasswordInput _ = False
    isLoginAction (ColorButtonSized _ label _ _ _ _ _) = label == "Log in"
    isLoginAction _ = False
    formInputIds commands =
      [ widgetId
      | command <- commands
      , widgetId <- case command of
          InputTextPersist inputId _ _ -> [inputId]
          InputPassword inputId _ _ -> [inputId]
          _ -> []
      ]
    needle `notElemText` haystack = not (needle `isInfixOf` haystack)
    maximumFontSize commands = maximum
      [size | PushFont size _ <- commands]

runMenuMatrixCase
  :: LoginMenuModel
  -> (LegacyCredentialAvailability, MenuMatrixCase)
  -> IO ()
runMenuMatrixCase model (legacyAvailability, matrixCase) = do
  let decision = resolveLaunchDisposition legacyAvailability
        (mmArgs matrixCase) (mmEnvironment matrixCase)
      commands = renderPreSession decision model
      isInteractive = mmExpected matrixCase == Right InteractiveMenu
      loginIds = filter isLoginMenuWidgetId (loginMenuWidgetIds commands)
  gateAssert (mmName matrixCase ++ ".disposition") (decision == mmExpected matrixCase)
  if isInteractive
    then do
      gateAssert (mmName matrixCase ++ ".window-count")
        (loginMenuWindowCount commands == 1)
      gateAssert (mmName matrixCase ++ ".widget-positive") (not (null loginIds))
    else do
      gateAssert (mmName matrixCase ++ ".not-interactive") (not (launchHasMenu decision))
      gateAssert (mmName matrixCase ++ ".window-zero")
        (loginMenuWindowCount commands == 0)
      gateAssert (mmName matrixCase ++ ".widget-range-zero") (null loginIds)
  putStrLn $ "LOGIN_MENU_ROW " ++ mmName matrixCase
    ++ " disposition=" ++ either (const "TerminalError") launchDispositionName decision
    ++ " windows=" ++ show (loginMenuWindowCount commands) ++ " PASS"

assertMalformedDirectiveExit :: LoginMenuModel -> MenuMatrixCase -> IO ()
assertMalformedDirectiveExit model matrixCase = do
  let decision = resolveLaunchDisposition LegacyCredentialsReadable
        (mmArgs matrixCase) (mmEnvironment matrixCase)
  case decision of
    Left launchError@InvalidLoginProfileEnvironment -> do
      let message = renderLaunchError launchError
      gateAssert "malformed automated profile directive used generic exit status"
        (launchErrorExitStatus launchError == 2)
      gateAssert "malformed automated profile directive was not a loud refusal"
        ("[LOGINMENU] REFUSE:" `isPrefixOf` message
          && "OPENGIRL_LOGIN_PROFILE" `isInfixOf` message
          && "menu=OFF" `isInfixOf` message)
      gateAssert "malformed automated profile directive rendered a menu"
        (menuOffInvariant model decision)
      putStrLn "LOGIN_MENU_TERMINAL malformed-profile-env exit=2 loud=PASS menu_windows=0 PASS"
    _ -> gateAssert "malformed automated profile directive was not terminal" False

assertAutomatedMissingLegacyExit :: LoginMenuModel -> IO ()
assertAutomatedMissingLegacyExit model = do
  let environment = [("OPENGIRL_NONINTERACTIVE", "1")]
      decision = resolveLaunchDisposition LegacyCredentialsUnavailable [] environment
  case decision of
    Left launchError@AutomatedLegacyCredentialsUnavailable -> do
      let message = renderLaunchError launchError
      gateAssert "missing automated legacy source used generic exit status"
        (launchErrorExitStatus launchError == 2)
      gateAssert "missing automated legacy source was not a loud refusal"
        ("[LOGINMENU] REFUSE:" `isPrefixOf` message
          && "TerminalCredentialError" `isInfixOf` message
          && "menu=OFF" `isInfixOf` message)
      gateAssert "missing automated legacy source rendered a menu"
        (menuOffInvariant model decision)
      gateAssert "noninteractive marker would show a blocking error dialog"
        (not (launchAllowsInteractiveErrors [] environment))
      gateAssert "human terminal launch would silently vanish"
        (launchAllowsInteractiveErrors [] [])
      -- [START-WORDS] who gets a box when the graphics cannot start; the environment is START HERE.cmd's.
      let kitEnvironment = [("OPENGIRL_HANGWD_DIR", "logs"), ("OPENGIRL_ORACLE_CHORD", "0"), ("GHCRTS", "-N6 -qn6")]
          startBox disposition args extra = launchShowsStartErrors disposition args (extra ++ kitEnvironment)
      gateAssert "the login menu would vanish without words when the graphics cannot start"
        (startBox InteractiveMenu [] [])
      gateAssert "the login menu's child would vanish without words when the graphics cannot start"
        (startBox DirectLastUsed [loginMenuHandoffFlag] [])
      gateAssert "a run without a person could hang on a graphics error box"
        (not (or [ startBox InteractiveMenu [] [("OPENGIRL_NONINTERACTIVE", "1")]
                 , startBox (DirectCredentialFile "creds.txt") [] [("OPENGIRL_CREDS", "creds.txt")]
                 , startBox ReplayNoCredentials ["--replay-mode"] []
                 , startBox (ExistingEarlyExit AudioWorkerExit) ["--audio-worker"] [] ]))
      putStrLn "LOGIN_MENU_TERMINAL missing-automated-legacy exit=2 loud=PASS dialog=OFF menu_windows=0 PASS"
    _ -> gateAssert "missing automated legacy source was not terminal" False

menuOffInvariant
  :: LoginMenuModel
  -> Either LaunchError LaunchDisposition
  -> Bool
menuOffInvariant model decision =
  not (launchHasMenu decision)
  && loginMenuWindowCount commands == 0
  && null (filter isLoginMenuWidgetId (loginMenuWidgetIds commands))
  where
    commands = renderPreSession decision model

runMenuNegativeControls :: LoginMenuModel -> IO ()
runMenuNegativeControls model = do
  let offSeeds =
        [ ("replay-mode", ["--replay-mode"], [])
        , ("auto-tp-zero", [], [("OPENGIRL_AUTO_TP", "0")])
        , ("skip-login", ["--skip-login"], [])
        ]
      invert decision = case decision of
        Right InteractiveMenu -> Right DirectLegacy
        _ -> Right InteractiveMenu
      invertedFailures =
        [ name
        | (name, args, environment) <- offSeeds
        , let mutated = invert (resolveLaunchDisposition LegacyCredentialsReadable args environment)
        , not (menuOffInvariant model mutated)
        ]
      ignoreReplay args environment = resolveLaunchDisposition LegacyCredentialsUnavailable
        (filter (`notElem` ["--replay-mode", "--replay-test-mode"]) args)
        environment
      autoZeroAbsent args environment = resolveLaunchDisposition LegacyCredentialsUnavailable args
        [ pair
        | pair@(name, value) <- environment
        , not (map toUpperAscii name == "OPENGIRL_AUTO_TP" && value == "0")
        ]
      replayMutated = ignoreReplay ["--replay-mode"] []
      autoMutated = autoZeroAbsent [] [("OPENGIRL_AUTO_TP", "0")]
      plainViaIgnoreReplay = ignoreReplay [] []
      plainViaAutoMutation = autoZeroAbsent [] []
      -- Seed the historical fault by claiming legacy readability before the
      -- missing-file probe has supplied its result.
      oldOrderMutation = resolveLaunchDisposition LegacyCredentialsReadable [] []
      missingLegacyExpected = resolveLaunchDisposition LegacyCredentialsUnavailable [] []
  gateAssert "negative control: inverted classifier escaped OFF matrix"
    (sort invertedFailures == sort (map (\(name, _, _) -> name) offSeeds))
  gateAssert "negative control: ignore-replay mutation was not caught"
    (not (menuOffInvariant model replayMutated))
  gateAssert "negative control: AUTO_TP=0-as-absent mutation was not caught"
    (not (menuOffInvariant model autoMutated))
  gateAssert "negative control: ignore-replay broke plain-human positive"
    (loginMenuWindowCount (renderPreSession plainViaIgnoreReplay model) == 1)
  gateAssert "negative control: AUTO_TP mutation broke plain-human positive"
    (loginMenuWindowCount (renderPreSession plainViaAutoMutation model) == 1)
  gateAssert "negative control: DirectLegacy-before-readability mutation was not caught"
    (launchHasMenu missingLegacyExpected
      && not (launchHasMenu oldOrderMutation)
      && loginMenuWindowCount (renderPreSession oldOrderMutation model) == 0)
  putStrLn $ "NEGCTL fault=classifier-inverted caught=True failures="
    ++ intercalate "," invertedFailures
  putStrLn "NEGCTL fault=ignore-replay-argv caught=True human_positive=PASS"
  putStrLn "NEGCTL fault=auto-tp-zero-absent caught=True human_positive=PASS"
  putStrLn "NEGCTL fault=directlegacy-before-readable caught=True human_positive=PASS"
  where
    toUpperAscii character
      | character >= 'a' && character <= 'z' = toEnum (fromEnum character - 32)
      | otherwise = character

-- | AFTER_WED row 72 (12-17).  A saved-login store this Windows user may not
-- restrict -- an elevated process wrote it, so BUILTIN\Administrators owns the
-- folder and the file, and a normal token has Modify there but no WRITE_DAC --
-- must not dead-end the login.  The chooser keeps refusing the store (never
-- read, never shown, never deleted) and offers the normal login form with ONE
-- plain line.  NEG: fails on 8fe90ec0a, where the chooser drew only "Saved
-- accounts need attention" with Reload / Exit and no way to log in.
--
-- The fixture stands in for the elevated writer with an OWNER RIGHTS ACE: it
-- replaces the owner's implicit rights with Modify, so read, write and delete
-- still work and rewriting the DACL does not.  Witnessed 12-17 on BoxName (Medium
-- IL, owner = the user) and on BoxName over ssh (High IL, owner =
-- BUILTIN\Administrators): icacls rc 5 on the file and on the folder, read OK,
-- folder rename OK, cleanup OK.
adminOwnedStoreSuite :: FilePath -> IO ()
adminOwnedStoreSuite directory = do
  let refusedDirectory = directory </> "row72-admin-owned" </> "login_profiles"
      refusedStore = refusedDirectory </> "creds.txt"
      sentinelText = "row72-refused-store-sentinel"
      sentinel = BSC.pack ("{\"schema\":\"" ++ sentinelText ++ "\"}")
      plainLine = "Your saved login can't be used: OpenGirl was run as administrator once."
        ++ " Log in again to save it."
      chooserFor store = renderLoginMenu (initialLoginMenuModel 1920 1080 0
        store (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady))
      occurrences needle haystack = length (filter (needle `isPrefixOf`) (tails haystack))
      isAccountInput (InputTextPersist widgetId _ _) = widgetId == loginMenuAccountInputId
      isAccountInput _ = False
      isPasswordInput (InputPassword widgetId _ _) = widgetId == loginMenuPasswordInputId
      isPasswordInput _ = False
      isLoginAction (ColorButtonSized _ label _ _ _ _ _) = label == "Log in"
      isLoginAction _ = False
      assertReachesLoginForm label commands = do
        let witness = show commands
        gateAssert (label ++ ".login-form")
          (any isAccountInput commands && any isPasswordInput commands
            && any isLoginAction commands)
        gateAssert (label ++ ".one-plain-line") (occurrences plainLine witness == 1)
        gateAssert (label ++ ".no-dead-end-screen")
          (not ("Saved accounts need attention" `isInfixOf` witness))
        gateAssert (label ++ ".no-acl-detail-no-contents")
          (not ("could not restrict" `isInfixOf` witness)
            && not (sentinelText `isInfixOf` witness))

  -- The refusal exactly as the chooser receives it.
  assertReachesLoginForm "adminstore.pure" (chooserFor (Left (StoreAclFailure refusedStore)))

  -- The same refusal from a real store on disk.
  createDirectoryIfMissing True refusedDirectory
  BS.writeFile refusedStore sentinel
  locks <- forM
    [ (refusedStore, "*S-1-3-4:(M)")
    , (refusedDirectory, "*S-1-3-4:(OI)(CI)M")
    ] $ \(path, grant) -> do
      (code, _, _) <- readProcessWithExitCode "icacls"
        [path, "/inheritance:r", "/grant:r", grant, "/Q"] ""
      pure code
  gateAssert "adminstore.fixture.locked" (all (== ExitSuccess) locks)
  loaded <- loadProfileStore refusedStore
  gateAssert "adminstore.fixture.store-refused"
    (loaded == Left (StoreAclFailure refusedStore))
  assertReachesLoginForm "adminstore.real" (chooserFor loaded)

  -- Paper for the fix: a plain save cannot go over this store (a write first
  -- restricts the folder, which needs the right this token lacks), and that
  -- refusal leaves the store byte for byte as it was.
  plainSave <- writeProfileStore refusedStore emptyProfileStore
  gateAssert "adminstore.paper.plain-save-refused"
    (plainSave == Left (StoreAclFailure refusedDirectory))
  untouched <- BS.readFile refusedStore
  gateAssert "adminstore.paper.store-untouched" (untouched == sentinel)
  putStrLn "ADMIN_STORE NEG PASS chooser=login-form plain-line=1 store=refused,untouched plain-save=refused"

  -- [ROW72 FIX] POS.  Only this refusal is worked around: a damaged store
  -- still opens on "Saved accounts need attention".
  let pureModel err = initialLoginMenuModel 1920 1080 0 (Left err)
        (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady)
  gateAssert "adminstore.fix.only-acl-refusal"
    (chooserStore (pureModel (StoreAclFailure refusedStore)) == Right emptyProfileStore
      && refusedStorePath (pureModel (StoreAclFailure refusedStore)) == Just refusedStore
      && chooserStore (pureModel StoreInvalidJSON) == Left StoreInvalidJSON
      && refusedStorePath (pureModel StoreInvalidJSON) == Nothing)
  gateAssert "adminstore.fix.way-out-text"
    (renameRefusedLine "C:\\OpenGirl\\login_profiles"
      == "OpenGirl can't use its saved logins folder (it was made by a Run as administrator)."
         <> " Rename or delete this folder, then start OpenGirl again: C:\\OpenGirl\\login_profiles")

  -- A save over the refused store moves its folder aside, byte for byte, and
  -- writes the new store where it was.
  (_, newStore) <- case upsertAccountProfile Nothing "Rowtest Resident"
      "row72-login-password" emptyProfileStore of
    Left message -> throwIO (GateFailure ("row72 profile construction failed: " ++ T.unpack message))
    Right result -> pure result
  let firstAside = refusedDirectory ++ ".refused-1"
  moved <- saveOverRefusedStore refusedStore newStore
  gateAssert "adminstore.fix.moved-aside" (moved == Right firstAside)
  firstAsideBytes <- BS.readFile (firstAside </> "creds.txt")
  gateAssert "adminstore.fix.aside-kept" (firstAsideBytes == sentinel)
  reloaded <- loadProfileStore refusedStore
  reloadedRevealed <- either (const (pure Nothing)) revealProfileStore reloaded
  gateAssert "adminstore.fix.new-store-loads" (reloadedRevealed == Just newStore)

  -- A second refused store: the next free name; an earlier aside is never
  -- written over.  The same lock as above, planted fresh.
  let plantRefused folder = do
        createDirectoryIfMissing True folder
        BS.writeFile (folder </> "creds.txt") sentinel
        forM_
          [ (folder </> "creds.txt", "*S-1-3-4:(M)")
          , (folder, "*S-1-3-4:(OI)(CI)M")
          ] $ \(path, grant) -> do
            (code, _, _) <- readProcessWithExitCode "icacls"
              [path, "/inheritance:r", "/grant:r", grant, "/Q"] ""
            gateAssert ("adminstore.fix.fixture-locked " ++ path) (code == ExitSuccess)
        planted <- loadProfileStore (folder </> "creds.txt")
        gateAssert ("adminstore.fix.fixture-refused " ++ folder)
          (planted == Left (StoreAclFailure (folder </> "creds.txt")))
      secondDirectory = directory </> "row72-second" </> "login_profiles"
      earlierAside = secondDirectory ++ ".refused-1"
      earlierMarker = BSC.pack "row72-earlier-aside"
  createDirectoryIfMissing True earlierAside
  BS.writeFile (earlierAside </> "marker.txt") earlierMarker
  plantRefused secondDirectory
  movedAgain <- saveOverRefusedStore (secondDirectory </> "creds.txt") newStore
  gateAssert "adminstore.fix.next-free-name"
    (movedAgain == Right (secondDirectory ++ ".refused-2"))
  earlierAfter <- BS.readFile (earlierAside </> "marker.txt")
  secondAsideBytes <- BS.readFile ((secondDirectory ++ ".refused-2") </> "creds.txt")
  gateAssert "adminstore.fix.never-over-an-aside"
    (earlierAfter == earlierMarker && secondAsideBytes == sentinel)

  -- Rename refused: a file held open inside the folder refuses the rename for
  -- any token (witnessed 12-17 on BoxName, Medium IL, and BoxName over ssh, High IL;
  -- an ACL without DELETE alone is NOT refused on the elevated token).
  -- Nothing moves, nothing is written, and the chooser shows the one line
  -- with the way out while creds.txt and OAuth stay usable.
  let thirdDirectory = directory </> "row72-rename-refused" </> "login_profiles"
      thirdStore = thirdDirectory </> "creds.txt"
  plantRefused thirdDirectory
  renameRefused <- withBinaryFile (thirdDirectory </> "hold.txt") WriteMode $ \_ ->
    saveOverRefusedStore thirdStore newStore
  thirdAbsolute <- Dir.makeAbsolute thirdDirectory
  gateAssert "adminstore.fix.rename-refused"
    (renameRefused == Left (StoreRenameRefused thirdAbsolute))
  nothingMoved <- Dir.doesPathExist (thirdDirectory ++ ".refused-1")
  thirdAfter <- BS.readFile thirdStore
  gateAssert "adminstore.fix.rename-refused-untouched"
    (not nothingMoved && thirdAfter == sentinel)
  let wayOut = either (T.pack . renderStoreError) (const "") renameRefused
      legacyResolved = ResolvedCredentials
        (CredentialFields "Legacy" "Resident" "fixture-legacy-secret")
        (OriginLegacy (directory </> "legacy.txt"))
      refusedMenu = (initialLoginMenuModel 1920 1080 0
        (Left (StoreAclFailure thirdStore)) (Right legacyResolved)
        (gateKeyring OAuthRuntimeReady)) { lmError = Just wayOut }
      refusedCommands = renderLoginMenu refusedMenu
      refusedWitness = show refusedCommands
      shown line = init (drop 1 (show (T.unpack line)))
  gateAssert "adminstore.fix.way-out-line-once"
    (wayOut == renameRefusedLine thirdAbsolute
      && occurrences (shown wayOut) refusedWitness == 1
      && occurrences plainLine refusedWitness == 0)
  gateAssert "adminstore.fix.way-out-keeps-other-logins"
    ("Continue with existing creds.txt" `isInfixOf` refusedWitness
      && 60400 `elem` loginMenuWidgetIds refusedCommands
      && loginMenuActionForEvent refusedMenu (ButtonClicked 60400)
           == Just (LaunchOAuthSetup ChatGPTOAuth)
      && not ("Saved accounts need attention" `isInfixOf` refusedWitness))
  putStrLn "ADMIN_STORE FIX PASS moved-aside=-1,-2 kept=bytes new-store=loads rename-refused=way-out-line,once,creds.txt+oauth"

profileStoreSuite
  :: FilePath
  -> FilePath
  -> LoginProfile
  -> LoginProfileStore
  -> IO ()
profileStoreSuite storePath legacyPath validProfile validStore = do
  let legacySearch = [legacyPath]
  written <- writeProfileStore storePath validStore
  gateAssert "profile store initial write/ACL failed" (written == Right ())
  -- An unmappable USERDOMAIN (OpenSSH sets WORKGROUP) must not break the ACL:
  -- the grant names the process token's SID, not DOMAIN\USERNAME.
  oldDomain <- lookupEnv "USERDOMAIN"
  setEnv "USERDOMAIN" "OPENGIRL-NO-SUCH-DOMAIN"
  badDomainWrite <- writeProfileStore storePath validStore
    `finally` maybe (unsetEnv "USERDOMAIN") (setEnv "USERDOMAIN") oldDomain
  gateAssert "profile store ACL depends on USERDOMAIN" (badDomainWrite == Right ())
  loaded <- loadProfileStore storePath
  loadedRevealed <- either (const (pure Nothing)) revealProfileStore loaded
  gateAssert "profile store round-trip" (loadedRevealed == Just validStore)
  entries <- listDirectory (takeDirectory storePath)
  gateAssert "profile store atomic temp residue"
    (all (not . isInfixOf ".tmp") entries)

  legacy <- readLegacyCredentials legacyPath
  gateAssert "legacy first-three-line parser drift" $ case legacy of
    Right fields -> cfFirst fields == "Legacy"
      && cfLast fields == "Resident"
      && cfPassword fields == "fixture-legacy-secret"
    Left _ -> False

  named <- resolveCredentialSource storePath legacySearch (DirectProfile "owner-main")
  gateAssert "valid named profile did not resolve" $ case named of
    Right resolved -> rcOrigin resolved == OriginProfile "owner-main"
      && cfFirst (rcFields resolved) == "Fixture"
    Left _ -> False
  skipped <- resolveCredentialSource storePath legacySearch DirectLastUsed
  gateAssert "valid --skip-login did not resolve last_used" $ case skipped of
    Right resolved -> rcOrigin resolved == OriginProfile "owner-main"
    Left _ -> False
  explicit <- resolveCredentialSource storePath legacySearch
    (DirectCredentialFile legacyPath)
  gateAssert "explicit credential file did not resolve" $ case explicit of
    Right resolved -> rcOrigin resolved == OriginExplicitFile legacyPath
    Left _ -> False

  accountLoginRequestGate storePath legacySearch
  dpapiStoreSuite (takeDirectory storePath) legacySearch

  assertDirectSourceFailure "unknown-profile" storePath legacyPath
    (DirectProfile "not-there")
  assertDirectSourceFailure "invalid-profile-id" storePath legacyPath
    (DirectProfile "not valid")

  let staleStore = validStore { lpsLastUsed = Just (LastUsedProfile "removed") }
  staleWritten <- writeProfileStore storePath staleStore
  gateAssert "stale fixture write failed" (staleWritten == Right ())
  assertDirectSourceFailure "stale-last-used" storePath legacyPath DirectLastUsed
  noLastWritten <- writeProfileStore storePath validStore { lpsLastUsed = Nothing }
  gateAssert "no-last fixture write failed" (noLastWritten == Right ())
  assertDirectSourceFailure "missing-last-used" storePath legacyPath DirectLastUsed

  let malformedLegacy = takeDirectory storePath </> "malformed-legacy.txt"
  BSC.writeFile malformedLegacy "Only\nTwo\n"
  assertDirectSourceFailure "malformed-explicit-creds" storePath legacyPath
    (DirectCredentialFile malformedLegacy)

  let duplicateStore = validStore
        { lpsProfiles = lpsProfiles validStore ++ lpsProfiles validStore }
      invalidIdStore = validStore
        { lpsProfiles = [validProfile { lpId = "bad id" }] }
      emptyFieldStore = validStore
        { lpsProfiles = [validProfile { lpFirst = "" }] }
      tooManyStore = validStore
        { lpsProfiles =
            [ validProfile { lpId = T.pack ("p" ++ show index) }
            | index <- [1 :: Int .. 65]
            ]
        }
  gateAssert "duplicate profile IDs accepted"
    (validateProfileStore duplicateStore == Left StoreDuplicateProfileId)
  gateAssert "invalid profile ID accepted"
    (validateProfileStore invalidIdStore == Left StoreInvalidProfileId)
  gateAssert "empty login field accepted"
    (validateProfileStore emptyFieldStore == Left StoreEmptyField)
  gateAssert "more than 64 profiles accepted"
    (validateProfileStore tooManyStore == Left StoreTooManyProfiles)

  let unknownSchemaBytes = BSC.pack
        "{\"schema\":\"babygirl-login-profiles/v99\",\"last_used\":null,\"profiles\":[]}\n"
  BS.writeFile storePath unknownSchemaBytes
  unknownResult <- loadProfileStore storePath
  unknownAfter <- BS.readFile storePath
  gateAssert "unknown schema was not rejected" (unknownResult == Left StoreUnknownSchema)
  gateAssert "unknown schema bytes were rewritten" (unknownAfter == unknownSchemaBytes)

  BSC.writeFile storePath
    "{\"schema\":\"babygirl-login-profiles/v1\",\"schema\":\"babygirl-login-profiles/v1\",\"last_used\":null,\"profiles\":[]}"
  duplicateKeyResult <- loadProfileStore storePath
  gateAssert "duplicate JSON key was not rejected"
    (duplicateKeyResult == Left StoreDuplicateJSONKey)

  BSC.writeFile storePath "not-json-and-never-echo-this-content"
  malformedStoreResult <- loadProfileStore storePath
  gateAssert "malformed profile store was not rejected"
    (malformedStoreResult == Left StoreInvalidJSON)
  assertDirectSourceFailure "malformed-store" storePath legacyPath
    (DirectProfile "owner-main")

  BS.writeFile storePath (BS.replicate (fromIntegral profileStoreMaxBytes + 1) 32)
  oversizedResult <- loadProfileStore storePath
  gateAssert "oversized profile store was not rejected"
    (oversizedResult == Left StoreTooLarge)
  putStrLn "PROFILE_STORE PASS schema=v2 duplicate_keys=REJECT max_bytes=1048576 atomic=PASS acl=PASS legacy=PASS"

-- | [LOGIN-STORE] The sealed (schema v2) profile store: T1-T3 of
-- DPAPI_STORE_DESIGN_2026-11-13, plus the file half of T5.  Runs as the
-- current Windows user against the real "Viewer.Dpapi"; no login, no network.
-- Fixture values are fake.
dpapiStoreSuite :: FilePath -> [FilePath] -> IO ()
dpapiStoreSuite directory legacySearch = do
  let path = directory </> "dpapi-creds.txt"
      secret = "fixture-secret-not-logged" :: Text
      trustedValue = "fixture-mfa-trusted" :: Text
      otherSecret = "fixture-other-secret" :: Text
      profileA = LoginProfile "dpapi-a" "Dpapi A" "DpapiA" "Resident"
        (SecretClear secret) (Just (SecretClear trustedValue))
      profileB = LoginProfile "dpapi-b" "Dpapi B" "DpapiB" "Resident"
        (SecretClear otherSecret) Nothing
      store = LoginProfileStore loginProfileSchema
        (Just (LastUsedProfile "dpapi-a")) [profileA, profileB]
      needles = concat
        [ [TE.encodeUtf8 value, B64.encode (TE.encodeUtf8 value)]
        | value <- [secret, trustedValue, otherSecret] ]
      leaks bytes = any (`BS.isInfixOf` bytes) needles
      plaintextKeys bytes =
        "\"password\"" `BS.isInfixOf` bytes || "\"mfa_trusted\"" `BS.isInfixOf` bytes
      isV2 bytes = "\"schema\":\"babygirl-login-profiles/v2\"" `BS.isInfixOf` bytes
      resolveA = resolveCredentialSource path legacySearch (DirectProfile "dpapi-a")
      passwordOf resolved = either (const Nothing) (Just . cfPassword . rcFields) resolved
      profileOf profileId loadedStore = case loadedStore of
        Right loadedOk -> listToMaybe [p | p <- lpsProfiles loadedOk, lpId p == profileId]
        Left _ -> Nothing
      sealedBytes stored = case stored of
        Just (SecretSealed sealed) -> Just sealed
        _ -> Nothing

  -- T1 round-trip: sealed on disk, equal after opening.
  written <- writeProfileStore path store
  gateAssert "dpapi.t1.write" (written == Right ())
  bytes1 <- BS.readFile path
  gateAssert "dpapi.t1.file-is-v2-and-sealed"
    (isV2 bytes1 && not (leaks bytes1) && not (plaintextKeys bytes1)
      && "\"password_dpapi\"" `BS.isInfixOf` bytes1
      && "\"mfa_trusted_dpapi\"" `BS.isInfixOf` bytes1)
  loaded1 <- loadProfileStore path
  gateAssert "dpapi.t1.loads-sealed-not-opened" $ case loaded1 of
    Right loadedOk -> all
      (\p -> isJust (sealedBytes (Just (lpPassword p)))
        && maybe True (isJust . sealedBytes . Just) (lpMfaTrusted p))
      (lpsProfiles loadedOk)
    Left _ -> False
  revealed1 <- either (const (pure Nothing)) revealProfileStore loaded1
  gateAssert "dpapi.t1.round-trip-equal" (revealed1 == Just store)
  resolved1 <- resolveA
  trusted1 <- profileMfaTrusted path "dpapi-a"
  gateAssert "dpapi.t1.point-of-use"
    (passwordOf resolved1 == Just (T.unpack secret) && trusted1 == Just trustedValue)
  putStrLn "DPAPI_STORE T1 PASS round-trip=equal file=v2 plaintext=absent"

  -- T2 a value this user cannot open: wrong field, flipped byte, cut short,
  -- and one the OS opens but that is not ours.  Never a crash, never a wipe.
  let goodPassword = profileOf "dpapi-a" loaded1 >>= sealedBytes . Just . lpPassword
      goodTrusted = profileOf "dpapi-a" loaded1 >>= sealedBytes . lpMfaTrusted
  (passwordBlob, trustedBlob) <- case (goodPassword, goodTrusted) of
    (Just passwordBytes, Just trustedBytes) -> pure (passwordBytes, trustedBytes)
    _ -> throwIO (GateFailure "dpapi.t2 fixture has no sealed values")
  noPrefix <- Dpapi.sealRawForTest Dpapi.FieldPassword "fixture-no-prefix-bytes"
  noPrefixBlob <- case noPrefix of
    Right sealed -> pure sealed
    Left _ -> throwIO (GateFailure "dpapi.t2 raw seal failed")
  let middle = BS.length passwordBlob `div` 2
      flipped = BS.concat
        [ BS.take middle passwordBlob
        , BS.singleton (BS.index passwordBlob middle `xor` 0xFF)
        , BS.drop (middle + 1) passwordBlob ]
      cases =
        [ ("wrong-field", trustedBlob, passwordBlob)
        , ("flipped-byte", flipped, flipped)
        , ("truncated", BS.take middle passwordBlob, BS.take middle passwordBlob)
        , ("no-inner-prefix", noPrefixBlob, noPrefixBlob)
        ] :: [(String, BS.ByteString, BS.ByteString)]
  forM_ cases $ \(label, badPassword, badTrusted) -> do
    let deadProfile = profileA
          { lpPassword = SecretSealed badPassword
          , lpMfaTrusted = Just (SecretSealed badTrusted) }
        deadStore = store { lpsProfiles = [deadProfile, profileB] }
    deadWritten <- writeProfileStore path deadStore
    gateAssert ("dpapi.t2." ++ label ++ ".fixture-write") (deadWritten == Right ())
    before <- BS.readFile path
    resolvedDead <- resolveA
    trustedDead <- profileMfaTrusted path "dpapi-a"
    after <- BS.readFile path
    gateAssert ("dpapi.t2." ++ label ++ ".password-unreadable-not-a-crash")
      (either (== CredentialSecretUnreadable "dpapi-a") (const False) resolvedDead)
    gateAssert ("dpapi.t2." ++ label ++ ".trusted-reads-as-none") (isNothing trustedDead)
    gateAssert ("dpapi.t2." ++ label ++ ".reads-do-not-touch-the-file") (before == after)
    gateAssert ("dpapi.t2." ++ label ++ ".message-is-plain")
      (not (leaks (BSC.pack (either (\err -> renderCredentialError err ++ show err) (const "") resolvedDead))))
    -- An unrelated save (another account logs in) must carry the dead value through.
    recorded <- recordSuccessfulOrigin path (OriginProfile "dpapi-b")
    reloadedDead <- loadProfileStore path
    let carried = profileOf "dpapi-a" reloadedDead
    gateAssert ("dpapi.t2." ++ label ++ ".no-wipe")
      (recorded == Right ()
        && (carried >>= sealedBytes . Just . lpPassword) == Just badPassword
        && (carried >>= sealedBytes . lpMfaTrusted) == Just badTrusted)
    resolvedOther <- resolveCredentialSource path legacySearch (DirectProfile "dpapi-b")
    gateAssert ("dpapi.t2." ++ label ++ ".other-account-still-opens")
      (passwordOf resolvedOther == Just (T.unpack otherSecret))
  putStrLn "DPAPI_STORE T2 PASS wrong-field=unreadable flipped=unreadable truncated=unreadable no-prefix=unreadable wipe=never"

  -- T3 upgrade: a v1 plaintext store loads, and the first save seals it.
  let v1Bytes = BS.concat
        [ "{\"schema\":\"babygirl-login-profiles/v1\","
        , "\"last_used\":{\"kind\":\"profile\",\"id\":\"dpapi-a\"},"
        , "\"profiles\":[{\"id\":\"dpapi-a\",\"label\":\"Dpapi A\",\"first\":\"DpapiA\","
        , "\"last\":\"Resident\",\"password\":\"", TE.encodeUtf8 secret
        , "\",\"mfa_trusted\":\"", TE.encodeUtf8 trustedValue, "\"}]}\n" ]
  BS.writeFile path v1Bytes
  loadedV1 <- loadProfileStore path
  resolvedV1 <- resolveA
  trustedV1 <- profileMfaTrusted path "dpapi-a"
  untouchedV1 <- BS.readFile path
  gateAssert "dpapi.t3.v1-loads-and-resolves"
    (isRight loadedV1 && passwordOf resolvedV1 == Just (T.unpack secret)
      && trustedV1 == Just trustedValue && untouchedV1 == v1Bytes)
  upgraded <- recordSuccessfulOrigin path (OriginProfile "dpapi-a")
  bytesV2 <- BS.readFile path
  resolvedV2 <- resolveA
  trustedV2 <- profileMfaTrusted path "dpapi-a"
  gateAssert "dpapi.t3.first-save-seals"
    (upgraded == Right () && isV2 bytesV2 && not (leaks bytesV2) && not (plaintextKeys bytesV2)
      && passwordOf resolvedV2 == Just (T.unpack secret) && trustedV2 == Just trustedValue)
  upgradedAgain <- recordSuccessfulOrigin path (OriginProfile "dpapi-a")
  resolvedAgain <- resolveA
  trustedAgain <- profileMfaTrusted path "dpapi-a"
  gateAssert "dpapi.t3.second-save-same-values"
    (upgradedAgain == Right () && passwordOf resolvedAgain == Just (T.unpack secret)
      && trustedAgain == Just trustedValue)
  -- No mixed form: plaintext keys under the v2 name are refused, not read.
  let mixedBytes = BS.concat
        [ "{\"schema\":\"babygirl-login-profiles/v2\"", BS.drop (BS.length "{\"schema\":\"babygirl-login-profiles/v1\"") v1Bytes ]
  BS.writeFile path mixedBytes
  mixedResult <- loadProfileStore path
  mixedAfter <- BS.readFile path
  gateAssert "dpapi.t3.mixed-form-refused"
    (mixedResult == Left StoreInvalidJSON && mixedAfter == mixedBytes)
  putStrLn "DPAPI_STORE T3 PASS v1=loads first-save=v2 plaintext=absent second-save=same mixed=REJECT"

  -- T5 (file half): nothing this suite left beside the store holds a fixture secret.
  leftovers <- listDirectory directory
  leaky <- fmap concat $ forM leftovers $ \name -> do
    isFile <- Dir.doesFileExist (directory </> name)
    if not isFile || name == takeFileName path
      then pure []
      else do
        contents <- BS.readFile (directory </> name)
        pure [name | leaks contents]
  gateAssert ("dpapi.t5.fixture-secret-in-a-sibling-file: " ++ show leaky) (null leaky)
  Dir.removeFile path
  putStrLn "DPAPI_STORE T5 PASS sibling_files=clean"

accountLoginRequestGate :: FilePath -> [FilePath] -> IO ()
accountLoginRequestGate storePath legacySearch = do
  let cases =
        [ ("single-word", "SoloAccount", "soloaccount", "SoloAccount", "Resident")
        , ("two-word", "Legacy Avatar", "legacy.avatar", "Legacy", "Avatar")
        -- A10 (alpha 11-10): a legacy username typed as "first.last" = the same pair and id.
        , ("dotted-legacy", "legacy.avatar", "legacy.avatar", "legacy", "avatar")
        , ("dotted-resident", "solo.resident", "solo", "solo", "Resident")
        ]
  forM_ cases $ \(label, accountName, expectedId, expectedFirst, expectedLast) -> do
    (profile, savedStore) <- case upsertAccountProfile
        Nothing accountName "synthetic-login-password" emptyProfileStore of
      Left message -> throwIO (GateFailure
        ("account profile construction failed: " ++ T.unpack message))
      Right result -> pure result
    gateAssert (label ++ " account did not produce an account-derived internal key")
      (lpId profile == expectedId)
    written <- writeProfileStore storePath savedStore
    gateAssert (label ++ " account save failed") (written == Right ())
    reloaded <- loadProfileStore storePath
    reloadedRevealed <- either (const (pure Nothing)) revealProfileStore reloaded
    gateAssert (label ++ " account did not reload") (reloadedRevealed == Just savedStore)
    resolved <- resolveCredentialSource storePath legacySearch
      (DirectProfile (T.unpack (lpId profile)))
    fields <- case resolved of
      Left err -> throwIO (GateFailure
        (label ++ " reloaded profile did not resolve: " ++ show err))
      Right value -> pure (rcFields value)
    let request = buildLoginParams (fallbackMachineIdentity "m74-offline-gate") LoginCredentials
          { lcFirstName = cfFirst fields
          , lcLastName = cfLast fields
          , lcPassword = cfPassword fields
          , lcStart = "last"
          , lcLoginURI = "https://login.invalid.example/"
          , lcChannel = "m74-offline-gate"
          , lcVersion = "0"
          , lcConsents = []
          , lcMfaCode = Nothing
          , lcMfaTrusted = Nothing
          }
        requestIdentity =
          (lookupStruct "first" request >>= rpcString,
           lookupStruct "last" request >>= rpcString)
    gateAssert (label ++ " login request carried the wrong first/last pair")
      (requestIdentity == (Just expectedFirst, Just expectedLast))
  putStrLn "LOGIN_ACCOUNT_DERIVATION PASS single=SoloAccount/Resident two=Legacy/Avatar dotted=legacy/avatar dotted-resident=solo/Resident save_reload_request=PASS"

legacySearchSuite :: FilePath -> LoginProfileStore -> IO ()
legacySearchSuite directory validStore = do
  let executableDirectory = directory </> "legacy-search-exe"
      launchDirectory = directory </> "legacy-search-repo"
      search = legacyCredentialSearchPaths executableDirectory launchDirectory
      executableCard = executableDirectory </> "creds.txt"
      repoCard = launchDirectory </> "creds.txt"
  createDirectory executableDirectory
  createDirectory launchDirectory
  gateAssert "legacy search order did not prefer executable directory"
    (search == [executableCard, repoCard])

  missing <- readLegacyCredentialsSearch search
  gateAssert "missing legacy search did not retain every attempted path" $ case missing of
    Left (CredentialLegacyNotFound attempted) -> attempted == search
    _ -> False

  BSC.writeFile repoCard "Repo\nResident\nrepo-fixture-secret\n"
  repoResolved <- readLegacyCredentialsSearch search
  gateAssert "repo-root legacy fallback did not resolve" $ case repoResolved of
    Right resolved -> rcOrigin resolved == OriginLegacy repoCard
      && cfFirst (rcFields resolved) == "Repo"
    Left _ -> False
  let repoModel = initialLoginMenuModel 1920 1080 0
        (Right validStore) repoResolved (gateKeyring OAuthRuntimeReady)
      repoCommands = renderLoginMenu repoModel
  gateAssert "menu legacy option disappeared for a readable shared source"
    (any isLegacyOption repoCommands)
  gateAssert "menu exposed the resolved legacy credential path"
    (not (repoCard `isInfixOf` show repoCommands))

  BSC.writeFile executableCard "Only\nTwo\n"
  malformedFirst <- readLegacyCredentialsSearch search
  gateAssert "broken executable card silently fell through to another account"
    (malformedFirst == Left (CredentialLegacyMalformed executableCard))
  let malformedAvailability = either (const LegacyCredentialsUnavailable)
        (const LegacyCredentialsReadable) malformedFirst
  gateAssert "plain unreadable legacy card did not fall back to the menu"
    (resolveLaunchDisposition malformedAvailability [] [] == Right InteractiveMenu)
  gateAssert "automated unreadable legacy card did not stay terminal"
    (resolveLaunchDisposition malformedAvailability []
      [("OPENGIRL_NONINTERACTIVE", "1")]
      == Left AutomatedLegacyCredentialsUnavailable)
  BSC.writeFile executableCard "Exe\nResident\nexe-fixture-secret\n"
  executableResolved <- readLegacyCredentialsSearch search
  gateAssert "executable legacy card did not win search order" $ case executableResolved of
    Right resolved -> rcOrigin resolved == OriginLegacy executableCard
      && cfFirst (rcFields resolved) == "Exe"
    Left _ -> False
  putStrLn $ "LEGACY_SEARCH PASS order=" ++ renderLegacySearchOrder search
    ++ " exe_first=PASS repo_fallback=PASS menu_source=HIDDEN"
    ++ " unreadable_human=MENU unreadable_automated=TERMINAL"
  where
    isLegacyOption (ButtonSized _ label _ _) = "creds.txt" `T.isInfixOf` label
    isLegacyOption _ = False

kitLaunchSmoke :: FilePath -> IO ()
kitLaunchSmoke directory = do
  let kitDirectory = directory </> "staged-gate-kit"
      launchDirectory = directory </> "staged-gate-root"
  createDirectory kitDirectory
  createDirectory launchDirectory
  let search = legacyCredentialSearchPaths kitDirectory launchDirectory
  probe <- readLegacyCredentialsSearch search
  gateAssert "staged no-credential kit unexpectedly found a legacy card" (isLeft probe)
  let availability = either (const LegacyCredentialsUnavailable)
        (const LegacyCredentialsReadable) probe
      decision = resolveLaunchDisposition availability [] []
      model = initialLoginMenuModel 1920 1080 0
        (Right emptyProfileStore) probe (gateKeyring OAuthRuntimeReady)
      commands = renderPreSession decision model
      loginIds = filter isLoginMenuWidgetId (loginMenuWidgetIds commands)
  gateAssert "plain staged no-credential kit did not select the menu"
    (decision == Right InteractiveMenu)
  gateAssert "plain staged no-credential kit emitted no menu commands"
    (loginMenuWindowCount commands == 1 && not (null loginIds))
  putStrLn $ "LOGIN_MENU_KIT_SMOKE disposition=InteractiveMenu ui_cmds="
    ++ show (length commands) ++ " network=0 viewers=0 PASS"

-- The login server finds a region by its PLAIN name (a %20-encoded multi-word
-- region falls back elsewhere, memory/lanes/lane-ALPHA_URI_START_TABLE_2026-10-28.md),
-- so both operator spellings must reach the wire with plain spaces.
startLocationFixture :: IO ()
startLocationFixture = do
  let plain = "uri:Blue Moon Bay&183&64&28"
      escaped = "uri:Blue%20Moon%20Bay&183&64&28"
      effective = "uri:Blue Moon Bay&183&64&28"
  gateAssert "plain-space START_LOC region was changed at the login seam"
    (effectiveStartLocation plain == effective)
  gateAssert "%20 START_LOC region was not decoded to plain spaces at the login seam"
    (effectiveStartLocation escaped == effective)
  gateAssert "START_LOC canonicalization is not idempotent"
    (effectiveStartLocation (effectiveStartLocation plain) == effective
      && effectiveStartLocation (effectiveStartLocation escaped) == effective)
  gateAssert "one-word START_LOC region was changed"
    (effectiveStartLocation "uri:Dore&128&128&40" == "uri:Dore&128&128&40")
  gateAssert "START_LOC home/last tokens were changed"
    (effectiveStartLocation "home" == "home"
      && effectiveStartLocation "last" == "last")
  putStrLn $ "START_LOC_FIXTURE inputs=Blue_Moon_Bay,Blue%20Moon%20Bay effective="
    ++ effective ++ " PASS"

-- [B6] "passwd" must be what Linden's own viewer sends: the MD5 of the UTF-8 bytes of the first 16 letters.  The
-- hashes below were computed outside this program (Python hashlib).  The rows marked * fail when the whole password
-- is hashed, or one byte per letter: then the right password is refused as a wrong one.
loginPasswordFixture :: IO ()
loginPasswordFixture = do
  let sixteen = "$1$1d64dce239c4437b7736041db089e1b9" :: String
      cyrillic = "$1$edee39c272b67afac0cef2d50d2405e7" :: String
      word = "\1087\1072\1088\1086\1083\1100" :: String  -- six Cyrillic letters, two bytes each
      sixteenCyrillic = word ++ word ++ take 4 word
      rows :: [(String, String, String)]
      rows =
        [ ("one letter", "x", "$1$9dd4e461268c8034f5c8564e155c67a6")
        , ("spaces at both ends stay", " a b ", "$1$b974a5b92e7c0d2421ea8b6b5cb52260")
        , ("16 letters", "abcdefghijklmnop", sixteen)
        , ("* 17 letters", "abcdefghijklmnopq", sixteen)
        , ("* 20 letters", "abcdefghijklmnopqrst", sixteen)
        , ("* accents", "p\228ssw\246rd", "$1$12841e4ba5e37d2fbfc78458c6714ade")
        , ("* 16 Cyrillic letters, 32 bytes, all count", sixteenCyrillic, cyrillic)
        , ("* 19 Cyrillic letters", sixteenCyrillic ++ drop 4 word ++ "1", cyrillic)
        ]
      wrong = [label | (label, plain, expected) <- rows, hashPassword plain /= expected]
      request = buildLoginParams (fallbackMachineIdentity "password-gate") LoginCredentials
        { lcFirstName = "Gate", lcLastName = "Resident", lcPassword = "abcdefghijklmnopqrst"
        , lcStart = "last", lcLoginURI = "https://login.invalid.example/"
        , lcChannel = "password-gate", lcVersion = "0", lcConsents = []
        , lcMfaCode = Nothing, lcMfaTrusted = Nothing }
  gateAssert ("login password hash differs from Linden's viewer for: " ++ show wrong) (null wrong)
  gateAssert "the login request's passwd is not the hash of the first 16 letters"
    ((lookupStruct "passwd" request >>= rpcString) == Just sixteen)
  putStrLn ("LOGIN_PASSWORD_FIXTURE rows=" ++ show (length rows) ++ " request=PASS")

-- [B6] When does a second request go out, and with which hash?  A made-up grid that knows one hash answers; every
-- row says what the person gets and which hashes were sent, in order.
loginSecondTryFixture :: IO ()
loginSecondTryFixture = do
  let first16 = "$1$1d64dce239c4437b7736041db089e1b9" :: String
      whole = "$1$6aa8de45918023095f6e831efe48d00b" :: String
      long = "abcdefghijklmnopqrst" :: String
      wrongPassword = LoginDenied "key" "Wrong name or password."
      stillThere = LoginDenied "presence" "You are already logged in."
      codeWanted = LoginMfaRequired "Enter your code."
      ask password answers = do
        sentRef <- newIORef ([] :: [String])
        let creds = LoginCredentials
              { lcFirstName = "Gate", lcLastName = "Resident", lcPassword = password
              , lcStart = "last", lcLoginURI = "https://login.invalid.example/"
              , lcChannel = "password-gate", lcVersion = "0", lcConsents = []
              , lcMfaCode = Nothing, lcMfaTrusted = Nothing }
            grid params = do
              let sent = maybe "none" id (lookupStruct "passwd" params >>= rpcString)
              modifyIORef' sentRef (sent :)
              pure (maybe (Right params) Left (answers sent))
        answer <- loginWithPasswordForms grid creds (buildLoginParams (fallbackMachineIdentity "password-gate") creds)
        sentHashes <- reverse <$> readIORef sentRef
        pure (either show (const "signed in") answer, sentHashes)
      knows right refusal sent = if sent == right then Nothing else Just refusal
      row label got want = gateAssert ("login second try, " ++ label ++ ": " ++ show got) (got == want)
  firstRight <- ask long (knows first16 wrongPassword)
  row "right on the first form" firstRight ("signed in", [first16])
  secondRight <- ask long (knows whole wrongPassword)
  row "right on the second form" secondRight ("signed in", [first16, whole])
  bothWrong <- ask long (knows "" wrongPassword)
  row "both wrong" bothWrong (show wrongPassword, [first16, whole])
  shortWrong <- ask (take 16 long) (knows "" wrongPassword)
  row "16 letters and wrong" shortWrong (show wrongPassword, [first16])
  otherRefusal <- ask long (knows whole stillThere)
  row "another refusal" otherRefusal (show stillThere, [first16])
  codeAfterSecond <- ask long (\sent -> Just (if sent == whole then codeWanted else wrongPassword))
  row "a sign-in code is wanted after the second form" codeAfterSecond (show codeWanted, [first16, whole])
  putStrLn "LOGIN_SECOND_TRY PASS rows=6"

assertDirectSourceFailure
  :: String
  -> FilePath
  -> FilePath
  -> LaunchDisposition
  -> IO ()
assertDirectSourceFailure label storePath legacyPath disposition = do
  result <- resolveCredentialSource storePath [legacyPath] disposition
  let decision = Right disposition
      emptyModel = initialLoginMenuModel 1920 1080 0
        (Right emptyProfileStore)
        (Left (CredentialLegacyMalformed legacyPath))
        (gateKeyring OAuthRuntimeReady)
  gateAssert (label ++ ".resolver-did-not-fail") (isLeft result)
  gateAssert (label ++ ".failure-rendered-menu") (menuOffInvariant emptyModel decision)
  putStrLn $ "LOGIN_SOURCE_ERROR " ++ label ++ " menu_windows=0 PASS"

-- | Fleet launchers are not part of the public tree (Envy ruling, 2026-12-15).
-- A file that is absent is recorded and its checks are skipped; the caller
-- prints the count and the names, so an absent file is never a silent pass.
-- A file that is present is read and checked exactly as before.
readFleetLauncher :: IORef [FilePath] -> FilePath -> IO (Maybe String)
readFleetLauncher skippedRef path = do
  present <- doesFileExist path
  if present
    then Just <$> readFile path
    else do
      modifyIORef skippedRef (\seen -> if path `elem` seen then seen else seen ++ [path])
      pure Nothing

assertLoginMenuStaticAuthority :: FilePath -> IO ()
assertLoginMenuStaticAuthority root = do
  skippedLaunchersRef <- newIORef []
  let readFleet = readFleetLauncher skippedLaunchersRef
  let menuPath = root </> "src" </> "Viewer" </> "LoginMenu.hs"
      preSessionPath = root </> "src" </> "Viewer" </> "PreSession.hs"
      launchDispositionPath = root </> "src" </> "Viewer" </> "LaunchDisposition.hs"
      loginPath = root </> "src" </> "Viewer" </> "Login.hs"
      loginProfilesPath = root </> "src" </> "Viewer" </> "LoginProfiles.hs"
      appPath = root </> "app" </> "OpenGirl.hs"
      launcherPath = root </> "tools" </> "agent_leg_launch.ps1"
      launchBatPath = root </> "launch.bat"
      stagedLaunchPath = root </> "tools" </> "staged_build_2026-07-25" </> "LAUNCH.ps1"
      maintainedLaunchers =
        [ root </> "tools" </> "arm_driver.ps1"
        , root </> "tools" </> "bench_capture.ps1"
        , root </> "tools" </> "cold_arm.ps1"
        , root </> "tools" </> "cohort_amd_tam.ps1"
        , root </> "tools" </> "cohort_amd_tam.sh"
        , root </> "tools" </> "harness.py"
        , root </> "tools" </> "oracle_run.ps1"
        , root </> "tools" </> "s4_amd_smoke.sh"
        , root </> "tools" </> "session11_fsi_cohort.ps1"
        , root </> "tools" </> "sky_iterate.sh"
        , root </> "tools" </> "test_tp.sh"
        ]
      maintainedReplayLaunchers =
        [ launcherPath
        , root </> "tools" </> "replay_bench.ps1"
        , root </> "tools" </> "opengirl_replay_watchdog.py"
        ]
  menuSource <- readFile menuPath
  preSessionSource <- readFile preSessionPath
  launchDispositionSource <- readFile launchDispositionPath
  loginSource <- readFile loginPath
  loginProfilesSource <- readFile loginProfilesPath
  appSource <- readFile appPath
  launcherSourceMaybe <- readFleet launcherPath
  launchBatSourceMaybe <- readFleet launchBatPath
  stagedLaunchSourceMaybe <- readFleet stagedLaunchPath
  sourceFiles <- listHaskellFiles (root </> "src")
  consumers <- fmap concat $ forM sourceFiles $ \path -> do
    source <- readFile path
    pure [path | "panelWindowCommand \"LoginMenu\"" `isInfixOf` source]
  gateAssert "LoginMenu manifest identity has another production consumer"
    (consumers == [menuPath])
  gateAssert "LoginMenu identity is not emitted exactly once by renderLoginMenu"
    (countSubstring "panelWindowCommand \"LoginMenu\"" menuSource == 1)
  gateAssert "renderPreSession interactive-only arm missing"
    ("renderPreSession (Right InteractiveMenu) = renderLoginMenu" `isInfixOf` menuSource
      && "renderPreSession _ = const []" `isInfixOf` menuSource)
  gateAssert "pre-session production loop bypasses disposition authority"
    ("renderPreSession (Right InteractiveMenu) frameModel" `isInfixOf` preSessionSource)
  gateAssert "OAuth setup lost executable-root lookup or working-directory pinning"
    ("getExecutablePath" `isInfixOf` preSessionSource
      && "oauthProviderSetupScript" `isInfixOf` preSessionSource
      && "cwd = Just executableDirectory" `isInfixOf` preSessionSource)
  gateAssert "startup does not guard chooser with InteractiveMenu"
    ("InteractiveMenu -> runPreSession exePath origCwd legacySearch suiteNote >>= exitWith"
      `isInfixOf` appSource)
  gateAssert "offline login screenshot branch no longer precedes launch classification"
    ("runPreSessionShot origCwd shot >>= exitWith" `isInfixOf` appSource
      && appearsBefore "parseLoginMenuShot args"
        "resolveLaunchDisposition legacyAvailability launchArgs launchEnvironment" appSource)
  gateAssert "offline login screenshot mode gained live selection side effects"
    ("ShotPreSession _ -> shotLoop hwnd runningRef shotOverlay initialModel" `isInfixOf` preSessionSource
      && "(ShotPreSession _, _) -> pure (ExitSuccess, [])" `isInfixOf` preSessionSource
      && "credentials=MOCK network=OFF writes=OFF" `isInfixOf` preSessionSource)
  -- [IMPORT x MFA] Envy 11-18: the first-launch import window is modal over the
  -- chooser.  A chooser that re-opens in the middle of a sign-in (a refused
  -- password, a consent prompt, the two-step code screen) must not offer it.
  -- The decision is one pure function, and the chooser's only call that starts
  -- the offer goes through it.
  gateAssert "import offer can open over a chooser that re-opened with a pending login failure"
    (importOfferAtChooserStart True (Nothing :: Maybe ())
      && not (importOfferAtChooserStart True (Just ()))
      && not (importOfferAtChooserStart False (Nothing :: Maybe ()))
      && not (importOfferAtChooserStart False (Just ()))
      && countSubstring "openImportDialogFirstLaunch importDialog" preSessionSource == 1
      && "when (importOfferAtChooserStart liveChooser pendingFailure)" `isInfixOf` preSessionSource)
  putStrLn "MFA_IMPORT_OFFER_GATE PASS fresh-live=offer reopened-with-failure=no-offer shot=no-offer call-site=1-guarded"
  gateAssert "credential defaults are not executable-root relative"
    (loginProfileStorePath == "login_profiles" </> "creds.txt"
      && legacyCredentialsPath == "creds.txt"
      && "legacyCredentialSearchPaths exeDir origCwd" `isInfixOf` appSource
      && appearsBefore "legacyCredentialSearchPaths exeDir origCwd"
        "resolveLaunchDisposition legacyAvailability launchArgs launchEnvironment" appSource)
  -- [LOGIN-STORE] T4: no code path may write a plaintext secret key, the
  -- sealing call may only ever pass the no-dialog flag, and no switch may
  -- bring a plaintext writer back.
  dpapiSource <- readFile (root </> "src" </> "Viewer" </> "Dpapi.hs")
  gateAssert "profile store can emit a plaintext secret key"
    (not ("\"password\" .=" `isInfixOf` loginProfilesSource)
      && not ("\"mfa_trusted\" .=" `isInfixOf` loginProfilesSource)
      && not ("ToJSON LoginProfile" `isInfixOf` loginProfilesSource)
      && "\"password_dpapi\" .=" `isInfixOf` loginProfilesSource)
  gateAssert "profile store gained a plaintext-writer switch"
    (not ("OPENGIRL_DPAPI" `isInfixOf` loginProfilesSource)
      && not ("OPENGIRL_DPAPI" `isInfixOf` dpapiSource)
      && not ("lookupEnv" `isInfixOf` dpapiSource))
  gateAssert "DPAPI calls pass a flag other than the no-dialog one"
    (countSubstring "uiForbidden outBlob" dpapiSource == 2
      && "uiForbidden = 0x1" `isInfixOf` dpapiSource
      && countSubstring "c_CryptProtectData inBlob" dpapiSource == 1
      && countSubstring "c_CryptUnprotectData inBlob" dpapiSource == 1)
  gateAssert "classifier and menu do not share the documented legacy search"
    ("normalise (executableDirectory </> legacyCredentialsPath)"
        `isInfixOf` loginProfilesSource
      && "normalise (launchDirectory </> legacyCredentialsPath)"
        `isInfixOf` loginProfilesSource
      && "readLegacyCredentialsSearch legacySearch"
        `isInfixOf` preSessionSource
      && "legacy_search=" `isInfixOf` appSource
      && "legacy_search=" `isInfixOf` preSessionSource)
  gateAssert "terminal directive errors are not wired to the fleet refusal exit"
    (("putStrLn (renderLaunchError classifierError)" `isInfixOf` appSource
        || "putStrLn visibleMessage" `isInfixOf` appSource)
      && "exitWith (ExitFailure (launchErrorExitStatus classifierError))" `isInfixOf` appSource)
  gateAssert "interactive pre-session terminal errors can still vanish behind the splash"
    (countSubstring
        "showErrorMessage \"OpenGirl - Login could not start\" visibleMessage"
        appSource == 2
      && "launchAllowsInteractiveErrors args launchEnvironment"
        `isInfixOf` appSource
      && "visiblePreSessionFailure" `isInfixOf` preSessionSource
      && "showErrorMessage \"OpenGirl - Login could not start\" message"
        `isInfixOf` preSessionSource
      && "AutomatedLegacyCredentialsUnavailable"
        `isInfixOf` launchDispositionSource)
  gateAssert "effective START_LOC is not decoded and logged at the login seam"
    ("effectiveStartLocation rawStartLoc" `isInfixOf` appSource
      && "[Login] start_loc_effective=" `isInfixOf` appSource
      && "uri:" `isInfixOf` loginSource
      && "decodeRegionComponent" `isInfixOf` loginSource
      && not ("encodeRegionComponent" `isInfixOf` loginSource)
      && "[Login] response start_location=" `isInfixOf` loginSource)
  gateAssert "a refused login is no longer gated on the chooser handoff"
    ("loginFailureResponse launchDisposition args" `isInfixOf` appSource
      && "TerminalLoginFailure -> exitFailure" `isInfixOf` appSource
      && "exitWith (ExitFailure loginRetryExitStatus)" `isInfixOf` appSource
      && "writeLoginFailureNote loginFailureNotePath" `isInfixOf` appSource
      && "clearLastUsedOrigin loginProfileStorePath origin" `isInfixOf` appSource)
  gateAssert "the chooser stopped marking the argv it spawns"
    (countSubstring "loginMenuHandoffFlag" preSessionSource == 3
      && "exitCode == ExitFailure loginRetryExitStatus" `isInfixOf` preSessionSource
      && "takeLoginFailureNote loginFailureNotePath" `isInfixOf` preSessionSource)
  forM_ maintainedLaunchers $ \path -> readFleet path >>= mapM_ (\launcher ->
    gateAssert ("launcher acquired the chooser handoff marker: " ++ path)
      (not (loginMenuHandoffFlag `isInfixOf` launcher)))
  gateAssert "automated startup witnesses lost the LOGINMENU prefix"
    ("[LOGINMENU] [LOGIN-SOURCE] disposition=" `isInfixOf` appSource
      && "[LOGINMENU] [LOGIN-MENU] disposition=" `isInfixOf` appSource)
  forM_ launcherSourceMaybe $ \launcherSource ->
    gateAssert "agent launcher lost unconditional replay args"
      ("@('--replay-mode','--replay-capture',$Cap)" `isInfixOf` launcherSource)
  forM_ launchBatSourceMaybe $ \launchBatSource ->
    gateAssert "launch.bat no longer reaches a live forwarded-argv launch"
      ("opengirl.exe %*" `isInfixOf` launchBatSource)
  forM_ stagedLaunchSourceMaybe $ \stagedLaunchSource ->
    gateAssert "staged live launcher lost classifier directives"
      ("Start-Process -FilePath $exe" `isInfixOf` stagedLaunchSource
        && "$env:DRAW_DIST=" `isInfixOf` stagedLaunchSource
        && "$env:START_LOC=" `isInfixOf` stagedLaunchSource
        && "$env:OPENGIRL_PERF_LOG_GATE=" `isInfixOf` stagedLaunchSource)
  forM_ maintainedLaunchers $ \path -> readFleet path >>= mapM_ (\launcher ->
    gateAssert ("maintained launcher missing OPENGIRL_NONINTERACTIVE: " ++ path)
      ("OPENGIRL_NONINTERACTIVE" `isInfixOf` launcher))
  forM_ maintainedReplayLaunchers $ \path -> readFleet path >>= mapM_ (\launcher ->
    gateAssert ("maintained replay launcher missing replay directive: " ++ path)
      ("--replay-mode" `isInfixOf` launcher))
  case PanelSpec.lookupPanelSpec "LoginMenu" of
    Nothing -> gateAssert "LoginMenu missing from PanelSpec" False
    Just spec -> do
      gateAssert "LoginMenu is not Modal" (PanelSpec.kind spec == PanelSpec.Modal)
      gateAssert "LoginMenu persistence drift" (PanelSpec.persistence spec == PanelSpec.Never)
      gateAssert "LoginMenu renderer owner drift"
        (PanelSpec.renderOwner spec == PanelSpec.Other "LoginMenu")
      gateAssert "LoginMenu became dockable"
        (case PanelSpec.dockPolicy spec of PanelSpec.NotDockable _ -> True; _ -> False)
  skippedLaunchers <- readIORef skippedLaunchersRef
  unless (null skippedLaunchers) $
    putStrLn $ "LOGIN_MENU_STATIC SKIPPED n=" ++ show (length skippedLaunchers)
      ++ " reason=fleet-launcher-absent-from-this-tree files="
      ++ intercalate "," (map (makeRelative root) skippedLaunchers)
  putStrLn $ "LOGIN_MENU_STATIC PASS consumer=Viewer.LoginMenu caller=InteractiveMenu"
    ++ " legacy_search=SHARED visible_error=PASS start_loc_effective=PASS"
    ++ " agent_replay=" ++ (if launcherPath `elem` skippedLaunchers then "SKIPPED" else "PASS")
    ++ " maintained_launchers="
    ++ show (length (filter (`notElem` skippedLaunchers) maintainedLaunchers))
    ++ (if null skippedLaunchers then ""
        else " skipped_launchers=" ++ show (length skippedLaunchers))
    ++ " replay_launchers="
    ++ show (length (filter (`notElem` skippedLaunchers) maintainedReplayLaunchers))
    ++ " live_launchers="
    ++ show (length (filter (`notElem` skippedLaunchers) [launchBatPath, stagedLaunchPath]))

countSubstring :: String -> String -> Int
countSubstring needle haystack
  | null needle = 0
  | otherwise = length [() | suffix <- tails haystack, needle `isPrefixOf` suffix]

substringIndex :: String -> String -> Maybe Int
substringIndex needle haystack = listToMaybe
  [index | (index, suffix) <- zip [0 :: Int ..] (tails haystack), needle `isPrefixOf` suffix]

appearsBefore :: String -> String -> String -> Bool
appearsBefore first second source = case
  (substringIndex first source, substringIndex second source) of
    (Just firstIndex, Just secondIndex) -> firstIndex < secondIndex
    _ -> False


-- Landmarks suite (Landmarks C1, 2026-11-04) -------------------------------

-- The Landmarks panel, /goto, universal search and Ellie read the ACCOUNT's Landmarks
-- folder; the old dev-box file is read once, guarded, never written (Envy's call B).
--   1. scan:   src/ + app/ (read at RUN time, so a NEG checkout is scanned by the same
--              exe): the path literal exactly once (its definition), its name only inside
--              the guarded loader, no write in the loader, no old writer left.
--   2. derive: serverLandmarksFrom on a tree with sub-folders, a graph cycle, non-landmark
--              items, a link and a Library decoy folder.
--   3. render: the panel draws exactly the folder's rows (no edit controls in C1); a row
--              click teleports by the landmark's ASSET id; the old-bookmarks section is
--              collapsed, opens, and teleports by region + position.
landmarksSuite :: FilePath -> IO ()
landmarksSuite root = do
  hits <- landmarksSourceScan root
  -- r4b: the pure colour rows run FIRST, so their LANDMARKS_COLOR lines print even when a later
  -- render assert fails (r4 QC 870bdfda7 stopped at the panel fixture before they ran).
  landmarksColorFixture
  landmarksDerivationFixture
  landmarksPanelFixture
  landmarksCreateFixture
  landmarksC4Fixture
  landmarksAssetFixture
  putStrLn ("LANDMARKS_GATE PASS scan=" ++ hits
            ++ " derive=folder+subfolders+cycle+decoy render=rows+no-edit+old-section+add-here click=asset+region+add-here viewers=0"
            ++ " create=bytes+zerocode+cb3+once+timeout"
            ++ " row=teleport+order+click population=none+count+pending asset=parse+parse-v2+grid+cache+retry"
            ++ " region-id=request-bytes+reply-decode+reply-dispatch+short-dropped"
            ++ " wave=retry-secs+none-3-tries+answered-2nd+partial-not-again+closed-in-wait+two-waves"
            ++ " color=green-n+red-0+contrast-4.5-3-themes+goth-online-green+clamp+raw-f3-0-1-2+render-exact-3-themes")

-- Landmarks r4 (owner 12-17): the people count in green, a 0 in red, one shade per theme
-- (landmarkPeopleColor, pure). The backgrounds MIRROR engine/ui_pick_theme.h: palettes[0].body
-- F7EAF1 (CaliGirl), palettes[1].body F1CA95 (CottageGirl, also checked 10 % darker for its wood
-- grain), ApplyOriginalGoth n1 = (.086, .086, .094) (GothGirl WindowBg). WCAG 2 contrast >= 4.5:1.
-- NEG: r3's single 0.2 0.95 0.35 reads 1.28:1 on CaliGirl and 1.03:1 on CottageGirl, and its 0 was green.
landmarksColorFixture :: IO ()
landmarksColorFixture = do
  let lin :: Double -> Double
      lin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
      luma :: (Double, Double, Double) -> Double
      luma (r, g, b) = 0.2126 * lin r + 0.7152 * lin g + 0.0722 * lin b
      contrast a c = (max (luma a) (luma c) + 0.05) / (min (luma a) (luma c) + 0.05)
      hexC :: Int -> (Double, Double, Double)
      hexC h = ( fromIntegral (h `div` 65536 `mod` 256) / 255
               , fromIntegral (h `div` 256 `mod` 256) / 255
               , fromIntegral (h `mod` 256) / 255 )
      dbl :: (Float, Float, Float) -> (Double, Double, Double)
      dbl (r, g, b) = (realToFrac r, realToFrac g, realToFrac b)
      darker k (r, g, b) = (r * k, g * k, b * k)
      bgs = [ (0, [hexC 0xF7EAF1]), (1, [hexC 0xF1CA95, darker 0.9 (hexC 0xF1CA95), hexC 0xDDB888, darker 0.85 (hexC 0xDDB888)])   -- CottageGirl before and since 12-27; 0.85 = 10 % of a black scene and the darkest grain
            , (2, [(0.086, 0.086, 0.094)]) ]
      isGreen (r, g, b) = g > r && g > b
      isRed (r, g, b) = r > g && r > b
      rows = [ (th, n, c, minimum [ contrast c bg | bg <- bl ])
             | (th, bl) <- bgs, n <- [0, 1, 7, 250 :: Int], let c = dbl (landmarkPeopleColor th n) ]
      shown = [ (th, n, fromIntegral (round (k * 100) :: Int) / 100 :: Double) | (th, n, _, k) <- rows ]
  mapM_ (\th -> putStrLn ("LANDMARKS_COLOR contrast theme=" ++ show th ++ " "
            ++ unwords [ "n=" ++ show n ++ ":" ++ show k | (t', n, k) <- shown, t' == th ])) [0, 1, 2 :: Int]
  gateAssert ("landmarks.color.contrast-4.5: " ++ show shown)
    (length rows == 12 && minimum [ k | (_, _, _, k) <- rows ] >= 4.5)
  gateAssert "landmarks.color.green-n-red-0"
    (and [ if n == 0 then isRed c else isGreen c | (_, n, c, _) <- rows ])
  gateAssert "landmarks.color.goth-keeps-online-green" (landmarkPeopleColor 2 7 == (0.2, 1.0, 0.2))
  gateAssert "landmarks.color.theme-clamps"
    (landmarkPeopleColor 9 7 == landmarkPeopleColor 2 7 && landmarkPeopleColor (-1) 0 == landmarkPeopleColor 0 0)
  -- Envy 12-17: raw f[3] 0 (ColorText, wraps) and 1 (ColorTextAtomic) keep their meaning; 2 = atomic +
  -- exact colour. Same op for all three, through cmdToRaw and cmdsToRaws alike.
  let three = [ColorText "a" 1 0 0, ColorTextAtomic "b" 1 0 0, ColorTextAtomicExact "c" 1 0 0]
      f3 r = let (_, _, _, w) = crF r in w
      viaOne = map cmdToRaw three
      viaList = cmdsToRaws three
  putStrLn ("LANDMARKS_COLOR raw-f3 cmdToRaw=" ++ show (map f3 viaOne) ++ " cmdsToRaws=" ++ show (map f3 viaList))
  gateAssert ("landmarks.color.raw-f3: " ++ show (map f3 viaOne, map f3 viaList))
    (map f3 viaOne == [0, 1, 2] && map f3 viaList == [0, 1, 2]
     && all ((== crType (cmdToRaw (ColorText "x" 0 0 0))) . crType) (viaOne ++ viaList))

-- Landmarks P4 (lane-GUI 2026-12-17): the region of a landmark asset record, the map grid a handle
-- names, the on-disk cache line format, and which failed reads are retried. r2: the live grid's
-- "version 2" record (region_id + local_pos, NO region_handle line; 12-17 look lmB, 6 of 6) parses to
-- its region id, and the id -> handle pair (RegionHandleRequest Low 309 / RegionIDAndHandleReply
-- Low 310) is checked byte for byte against the public template and through the real receive path.
-- NEG rows: no region line at all, a null / non-UUID region id, a zero handle, trailing junk, a
-- null / short / non-hex asset id, a reply short of its block.
landmarksAssetFixture :: IO ()
landmarksAssetFixture = do
  let h = 1099511628032256 :: Word64   -- grid (1000, 1001): (256000 << 32) | 256256
      h2 = 1099511628032000 :: Word64  -- grid (1000, 1000)
      aid = "1a2b3c4d-0000-4000-8000-00000000abcd" :: T.Text
      bid = "FFEEDDCC-1111-4111-8111-111111111111" :: T.Text
      rid = "11111111-2222-3333-4444-555555555555" :: T.Text
      body = "Landmark version 2\nregion_id 11111111-2222-3333-4444-555555555555\nlocal_pos 128.5 64 22\nregion_handle 1099511628032256\n" :: String
      -- The live shape: region_id + local_pos, no region_handle line.
      v2 = "Landmark version 2\nregion_id 11111111-2222-3333-4444-555555555555\nlocal_pos 128.5 64 22\n" :: String
  gateAssert "landmarks.asset.parse" (LA.parseLandmarkRegion (BSC.pack body) == Just (LA.LmRegionHandle h))
  gateAssert "landmarks.asset.parse-crlf"
    (LA.parseLandmarkRegion (BSC.pack (concatMap (\c -> if c == '\n' then "\r\n" else [c]) body)) == Just (LA.LmRegionHandle h))
  gateAssert ("landmarks.asset.parse-v2: " ++ show (LA.parseLandmarkRegion (BSC.pack v2)))
    (LA.parseLandmarkRegion (BSC.pack v2) == Just (LA.LmRegionId rid))
  gateAssert "landmarks.asset.parse-v2-crlf-upper"
    (LA.parseLandmarkRegion "Landmark version 2\r\nregion_id 11111111-2222-3333-4444-55555555AAAA\r\nlocal_pos 1 2 3\r\n"
       == Just (LA.LmRegionId "11111111-2222-3333-4444-55555555aaaa"))
  gateAssert "landmarks.asset.zero-handle-falls-to-id"
    (LA.parseLandmarkRegion "region_handle 0\nregion_id 11111111-2222-3333-4444-555555555555\n" == Just (LA.LmRegionId rid))
  gateAssert "landmarks.asset.no-region-line" (LA.parseLandmarkRegion "Landmark version 2\nlocal_pos 1 2 3\n" == Nothing)
  gateAssert "landmarks.asset.null-region-id"
    (LA.parseLandmarkRegion "Landmark version 2\nregion_id 00000000-0000-0000-0000-000000000000\nlocal_pos 1 2 3\n" == Nothing)
  gateAssert "landmarks.asset.bad-region-id" (LA.parseLandmarkRegion "region_id 11111111-2222\n" == Nothing)
  gateAssert "landmarks.asset.zero-handle" (LA.parseLandmarkRegion "region_handle 0\n" == Nothing)
  gateAssert "landmarks.asset.junk-handle" (LA.parseLandmarkRegion "region_handle 12x\n" == Nothing)
  gateAssert ("landmarks.asset.grid: " ++ show (LA.gridOfRegionHandle h)) (LA.gridOfRegionHandle h == (1000, 1001))
  gateAssert "landmarks.asset.grid-key" (LA.landmarkGridKey (1000, 1001) == "1000,1001")
  gateAssert "landmarks.asset.valid-id"
    (LA.validAssetId aid && LA.validAssetId bid
     && not (LA.validAssetId "00000000-0000-0000-0000-000000000000")
     && not (LA.validAssetId "1a2b3c4d")
     && not (LA.validAssetId "1a2b3c4g-0000-4000-8000-00000000abcd"))
  -- r2 cache: asset -> region (a handle or a region id); an r1 line (asset handle) still reads.
  let cid = "2b3c4d5e-0000-4000-8000-00000000abcd" :: T.Text
      cacheText = T.concat [ LA.cacheLine aid (LA.LmRegionHandle h), "not a cache line\n"
                           , LA.cacheLine bid (LA.LmRegionHandle h2), LA.cacheLine aid (LA.LmRegionHandle 0)
                           , LA.cacheLine cid (LA.LmRegionId "11111111-2222-3333-4444-55555555AAAA")
                           , "3c4d5e6f-0000-4000-8000-00000000abcd 00000000-0000-0000-0000-000000000000\n" ]
      parsed = LA.parseCacheText (BSC.pack (T.unpack cacheText))
  gateAssert ("landmarks.asset.cache-roundtrip: " ++ show parsed)
    (parsed == Map.fromList [ (aid, LA.LmRegionHandle h), (T.toLower bid, LA.LmRegionHandle h2)
                            , (cid, LA.LmRegionId "11111111-2222-3333-4444-55555555aaaa") ])
  gateAssert "landmarks.asset.retry-classes"
    (map LA.fetchOutcomeRetries [ LA.LmTransport, LA.LmHttp 503, LA.LmHttp 429, LA.LmHttp 404, LA.LmNoRegion
                                , LA.LmRegion (LA.LmRegionHandle h), LA.LmRegion (LA.LmRegionId rid) ]
       == [True, True, True, False, False, False, False])
  -- r2: the id -> handle pair against the template, bytes laid out by hand (not by our encoder):
  -- flags, sequence (big-endian), extra-header length, the Low number, then the block. The handle
  -- is U64 little-endian: low word 256256 = 0x0003E900 first, then 256000 = 0x0003E800.
  let ridBytes = [0x11, 0x11, 0x11, 0x11, 0x22, 0x22, 0x33, 0x33, 0x44, 0x44, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55]
      ridU = LLUUID (BS.pack ridBytes)
      hBytes = [0x00, 0xE9, 0x03, 0x00, 0x00, 0xE8, 0x03, 0x00]
      replyPkt = BS.pack ([0x00, 0, 0, 0, 9, 0, 0xFF, 0xFF, 0x01, 0x36] ++ ridBytes ++ hBytes)
  gateAssert "landmarks.region-id.request-bytes"
    (regionHandleRequestPacket 7 ridU == BS.pack ([0x40, 0, 0, 0, 7, 0, 0xFF, 0xFF, 0x01, 0x35] ++ ridBytes))
  gateAssert ("landmarks.region-id.reply-decode: " ++ show (decodeRegionIDAndHandleReply (BS.drop 10 replyPkt)))
    (decodeRegionIDAndHandleReply (BS.drop 10 replyPkt) == Just (ridU, h))
  gateAssert "landmarks.region-id.reply-short" (decodeRegionIDAndHandleReply (BS.drop 11 replyPkt) == Nothing)
  -- Through the real receive path: Low 310 reaches the callback once, with the decoded id and handle;
  -- a packet one byte short of the block never does.
  gotRef <- newIORef []
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
    cfg <- newUdpConfig sock (LLUUID (BS.replicate 16 0x21)) (LLUUID (BS.replicate 16 0x22)) 0 terrain
    writeIORef (ucOnRegionIDAndHandleReply cfg) $ \r hh -> modifyIORef' gotRef ((uuidToString r, hh) :)
    handlePacket cfg replyPkt
    handlePacket cfg (BS.pack ([0x00, 0, 0, 0, 10, 0, 0xFF, 0xFF, 0x01, 0x36] ++ ridBytes ++ take 7 hBytes))
  got <- readIORef gotRef
  gateAssert ("landmarks.region-id.reply-dispatch: " ++ show got) (got == [(T.unpack rid, h)])
  -- r3: the real wave loop with fake effects. A wave with no answer at all is asked again after
  -- 15 s, then 30 s (3 tries); a wave with any answer is not; a panel closed during the wait stops
  -- it. Sends are counted per id, every sleep is added up (each try with a missing id polls 5 s).
  let waveRun answerOnTry closeAtMs ids = do
        sentRef <- newIORef (Map.empty :: Map.Map T.Text Int)
        ansRef <- newIORef (Map.empty :: Map.Map T.Text Word64)
        sleptRef <- newIORef (0 :: Int)
        let send t = do
              n <- atomicModifyIORef' sentRef
                     (\m -> let k = Map.findWithDefault 0 t m + 1 in (Map.insert t k m, k))
              when (answerOnTry t n) $ modifyIORef' ansRef (Map.insert t 7)
              pure True
            sleepMs ms = modifyIORef' sleptRef (+ ms)
            open = (< closeAtMs) <$> readIORef sleptRef
        r <- LA.resolveInWaves send sleepMs open (readIORef ansRef) ids
        sentN <- Map.elems <$> readIORef sentRef
        slept <- readIORef sleptRef
        pure (r, sentN, slept)
      never _ _ = False
  gateAssert ("landmarks.region-id.wave-retry-secs: " ++ show LA.regionWaveRetrySecs)
    (LA.regionWaveRetrySecs == [15, 30])
  w1 <- waveRun never maxBound ["a", "b"]
  gateAssert ("landmarks.region-id.wave-none-3-tries: " ++ show w1) (w1 == ((6, 2), [3, 3], 60000))
  w2 <- waveRun (\_ n -> n >= 2) maxBound ["a", "b"]
  gateAssert ("landmarks.region-id.wave-answered-2nd-try: " ++ show w2) (w2 == ((4, 1), [2, 2], 20000))
  w3 <- waveRun (\t _ -> t == "a") maxBound ["a", "b"]
  gateAssert ("landmarks.region-id.wave-partial-not-again: " ++ show w3) (w3 == ((2, 0), [1, 1], 5000))
  w4 <- waveRun never 10000 ["a", "b"]
  gateAssert ("landmarks.region-id.wave-closed-in-wait: " ++ show w4) (w4 == ((2, 0), [1, 1], 10000))
  w5 <- waveRun never maxBound ["a", "b", "c", "d", "e"]
  gateAssert ("landmarks.region-id.wave-two-waves: " ++ show w5) (w5 == ((15, 4), [3, 3, 3, 3, 3], 120000))
  -- r1: the first 2 reads of a session are logged; a body's ids never reach the log, lines are
  -- escaped, at most 120 characters. NEG: an unmasked head would carry the region_id.
  let logHead = LA.bodyHeadForLog (BSC.pack body)
  gateAssert ("landmarks.asset.log-head: " ++ BSC.unpack logHead)
    (logHead == BSC.pack (take 120 "Landmark version 2\\nregion_id <uuid>\\nlocal_pos 128.5 64 22\\nregion_handle 1099511628032256\\n")
     && not (BSC.isInfixOf "11111111-2222" logHead))
  gateAssert "landmarks.asset.log-head-cap"
    (BSC.length (LA.bodyHeadForLog (BSC.replicate 500 'x')) == 120
     && LA.bodyHeadForLog "a\r\tb\1" == "a\\r\\tb.")

-- Landmarks S3 (2026-11-23): the CreateInventoryItem packet, byte for byte against the public message
-- template (sha8 1D133208, lines 6834-6852): Low 305, AgentData, then the InventoryBlock in template
-- order; the zerocode flag is set, the packet is shorter than raw, and it decodes back to the raw bytes.
-- Three quick creates get three distinct CallbackIDs; each reply matches once; a create with no reply
-- is returned by the timeout sweep, by its own CallbackID and name.
landmarksCreateFixture :: IO ()
landmarksCreateFixture = do
  let u b = LLUUID (BS.replicate 16 b)
      pkt = createInventoryItemPacket (u 0x11) (u 0x22) 7 0x01020304 (u 0x33) 0x7FFFFFFF 3 3 "BGLM"
      raw = BS.pack $ concat
        [ [0x40, 0, 0, 0, 7, 0]                 -- reliable, seq 7 (big-endian), no extra header
        , [0xFF, 0xFF, 0x01, 0x31]              -- Low 305 CreateInventoryItem
        , replicate 16 0x11, replicate 16 0x22  -- AgentID, SessionID
        , [4, 3, 2, 1]                          -- CallbackID 0x01020304, U32 little-endian
        , replicate 16 0x33                     -- FolderID
        , replicate 16 0                        -- TransactionID (null)
        , [0xFF, 0xFF, 0xFF, 0x7F]              -- NextOwnerMask
        , [3, 3, 0]                             -- Type, InvType, WearableType
        , [5, 0x42, 0x47, 0x4C, 0x4D, 0]        -- Name "BGLM" (Variable 1, NUL-terminated)
        , [1, 0]                                -- Description ""
        ]
  gateAssert "landmarks.create.zerocode-flag" (BS.take 1 pkt == BS.pack [0xC0])
  gateAssert "landmarks.create.packet-bytes" (BS.drop 1 (zeroCodeDecode pkt) == BS.drop 1 raw)
  gateAssert "landmarks.create.packet-zerocoded" (BS.length pkt < BS.length raw)
  cbs <- replicateM 3 (landmarkCreateBegin "BGLM-gate")
  gateAssert ("landmarks.create.callback-unique: " ++ show cbs) (length (group (sort cbs)) == 3 && all (> 0) cbs)
  firsts <- mapM landmarkCreateReplied cbs
  seconds <- mapM landmarkCreateReplied cbs
  gateAssert "landmarks.create.reply-matches-once" (and firsts && not (or seconds))
  late <- landmarkCreateBegin "BGLM-late"
  expired <- landmarkCreateExpired (-1)
  gateAssert ("landmarks.create.timeout: " ++ show expired) (expired == [(late, "BGLM-late")])
  none <- landmarkCreateExpired (-1)
  gateAssert "landmarks.create.timeout-once" (null none)

-- c4 (lane-BUG 2026-11-23): Enter in the rename box applies the rename (renameToSend: the Enter path has an
-- empty live box and the stored name), and a landmark row removed to Trash hides at the click for
-- landmarkHideSecs (60 s), comes back with a visible line and its Undo dropped if the server list still
-- holds it, and is pruned once the list drops it. PLANTs: the old rules, printed.
landmarksC4Fixture :: IO ()
landmarksC4Fixture = do
  let lm i n = ServerLandmark { slName = n, slDesc = "", slItemId = i, slAssetId = ""
                              , slCategory = "", slRegion = Nothing }
      a = lm "id-a" "Alpha"
      b = lm "id-b" "Beta"
      t0 = 1000 :: Double
      hidden = Map.fromList [("id-b", t0)]
      ids = map slItemId
      enterNew = renameToSend "" (Just ("id-x", "New", False))
  -- Rename: Enter (empty live box) sends the stored name; OK prefers the live box; empty = nothing.
  gateAssert "lmk.c4.enter-sends" (enterNew == Just ("id-x", False, "New"))
  gateAssert "lmk.c4.ok-live" (renameToSend "Live" (Just ("id-x", "Old", False)) == Just ("id-x", False, "Live"))
  gateAssert "lmk.c4.empty-none" (renameToSend "" (Just ("id-x", "", False)) == Nothing)
  gateAssert "lmk.c4.not-renaming-none" (renameToSend "Live" Nothing == Nothing)
  -- PLANT: the old Enter clause only stored the text; nothing went out until OK.
  let oldEnter :: Text -> Maybe (String, Text, Bool) -> Maybe (String, Bool, Text)
      oldEnter _ _ = Nothing
      plantEnter = oldEnter "" (Just ("id-x", "New", False))
  putStrLn ("lmk.c4.plant old-enter (store only) sends " ++ show plantEnter ++ "; new sends " ++ show enterNew)
  gateAssert "lmk.c4.plant-old-enter-sends-nothing" (plantEnter == Nothing && plantEnter /= enterNew)
  -- Hide: B removed (hidden) at t0.
  gateAssert "lmk.c4.hide-1s" (ids (visibleLandmarkRows (t0 + 1) hidden [a, b]) == ["id-a"])
  gateAssert "lmk.c4.hide-kept-1s" (landmarkHiddenStep (t0 + 1) hidden [a, b] == (hidden, []))
  let (keptBack, back) = landmarkHiddenStep (t0 + 61) hidden [a, b]
  gateAssert "lmk.c4.back-61s-rows" (ids (visibleLandmarkRows (t0 + 61) hidden [a, b]) == ["id-a", "id-b"])
  gateAssert "lmk.c4.back-61s-warn" (Map.null keptBack && ids back == ["id-b"])
  gateAssert "lmk.c4.comeback-line"
    (map landmarkComebackLine back == ["Couldn't remove 'Beta': it's still in your Landmarks."])
  gateAssert "lmk.c4.comeback-undo-cleared"
    (clearUndoFor id (ids back) (Just ("id-b" :: Text, "parent" :: String)) == Nothing)
  gateAssert "lmk.c4.comeback-undo-other-kept"
    (clearUndoFor id (ids back) (Just ("id-a" :: Text, "parent" :: String)) == Just ("id-a", "parent"))
  gateAssert "lmk.c4.undo-shown" (ids (visibleLandmarkRows (t0 + 1) (Map.delete "id-b" hidden) [a, b]) == ["id-a", "id-b"])
  let (keptPrune, backPrune) = landmarkHiddenStep (t0 + 1) hidden [a]
      pruned = Map.size hidden - Map.size keptPrune
  gateAssert "lmk.c4.prune" (pruned == 1 && null backPrune)
  -- PLANT: the old panel had no filter, so B still showed 1 s after the click.
  let oldVisible :: Double -> Map.Map Text Double -> [ServerLandmark] -> [ServerLandmark]
      oldVisible _ _ rs = rs
      plantRows = oldVisible (t0 + 1) hidden [a, b]
  putStrLn ("lmk.c4.plant old-rule (no filter) at t0+1 shows " ++ show (map slName plantRows))
  gateAssert "lmk.c4.plant-old-rule-shows-B" ("id-b" `elem` ids plantRows)
  putStrLn ("LMK_C4_GATE PASS enter=send ok=live empty=none hide=1s back=61s undo=shown prune=" ++ show pruned
            ++ " plant-hide=B plant-enter=none comeback=undo-cleared+line")

landmarksSourceScan :: FilePath -> IO String
landmarksSourceScan root = do
  files <- (++) <$> haskellSourcesUnder (root </> "src") <*> haskellSourcesUnder (root </> "app")
  gateAssert "landmarks.scan.sources: found too few .hs files under src/ + app/" (length files > 100)
  texts <- forM files $ \p -> do
    -- CR dropped: a Windows checkout (core.autocrlf=true) ends every line with "\r", and the
    -- exact-line match that finds the loader then never fires (BoxName run fixe_142b89cd, 11-04).
    body <- filter (/= '\r') . BSC.unpack <$> BS.readFile p
    pure (map (\c -> if c == '\\' then '/' else c) (makeRelative root p), lines body)
  let isComment l = "--" `isPrefixOf` dropWhile isSpace l
      code = [ (p, n, l) | (p, ls) <- texts, (n, l) <- zip [1 :: Int ..] ls, not (isComment l) ]
      panelStatePath = "src/Viewer/GUI/PanelState.hs"
      psLines = maybe [] id (lookup panelStatePath texts)
      -- The loader region: from the path's signature to the first top-level line that is
      -- not the path / the loader itself (blank, indented and comment lines continue it).
      regionStart = listToMaybe [ n | (n, l) <- zip [1 :: Int ..] psLines, l == "oldLocalBookmarksPath :: IO FilePath" ]
      continues l = case l of
        [] -> True
        (c : _) -> isSpace c || isComment l
                   || any (`isPrefixOf` l) ["oldLocalBookmarksPath", "loadOldLocalBookmarks"]
      region = case regionStart of
        Nothing -> []
        Just s -> takeWhile (continues . snd) (drop (s - 1) (zip [1 :: Int ..] psLines))
      inRegion p n = p == panelStatePath && n `elem` map fst region
      at (p, n, _) = p ++ ":" ++ show n
      writeOps = ["WriteMode", "AppendMode", "ReadWriteMode", "writeFile", "appendFile", "hPutStr", "removeFile", "renameFile"]
      pathHits = [ h | h@(_, _, l) <- code, "landmarks.txt" `isInfixOf` l ]
      pathDef = [ h | h@(p, _, l) <- pathHits, p == panelStatePath
                    , "oldLocalBookmarksPath = (</> \"landmarks.txt\") <$> DevRoot.getDevRoot" `isPrefixOf` l ]
      strayPath = [ h | h <- pathHits, h `notElem` pathDef ]
      strayName = [ h | h@(p, n, l) <- code, "oldLocalBookmarksPath" `isInfixOf` l, not (inRegion p n) ]
      regionWrites = [ (panelStatePath, n, l) | (n, l) <- region, not (isComment l), any (`isInfixOf` l) writeOps ]
      regionText = concatMap snd region
      unguarded = not ("doesFileExist" `isInfixOf` regionText && "catch" `isInfixOf` regionText)
      oldWriter = [ h | h@(_, _, l) <- code, "saveLandmarks" `isInfixOf` l ]
      violations =
           [ "landmarks.scan.no-loader (no oldLocalBookmarksPath definition in " ++ panelStatePath ++ ")" | null region ]
        ++ [ "landmarks.scan.path-definition (expected exactly 1, found " ++ show (length pathDef) ++ ")" | length pathDef /= 1 ]
        ++ [ "landmarks.scan.path-elsewhere " ++ at h | h <- strayPath ]
        ++ [ "landmarks.scan.outside-loader " ++ at h | h <- strayName ]
        ++ [ "landmarks.scan.write " ++ at h | h <- regionWrites ]
        ++ [ "landmarks.scan.unguarded (loader lacks doesFileExist + catch)" | not (null region), unguarded ]
        ++ [ "landmarks.scan.old-writer " ++ at h | h <- oldWriter ]
  forM_ violations $ \v -> putStrLn ("LANDMARKS_SCAN VIOLATION " ++ v)
  gateAssert ("landmarks.scan: " ++ show (length violations) ++ " violation(s): " ++ intercalate "; " violations)
    (null violations)
  pure ("1-guarded-read/" ++ show (length region) ++ "-line-loader/0-writes")

landmarksDerivationFixture :: IO ()
landmarksDerivationFixture = do
  let item n i a = InvEntryItem n i 3 3 a (n ++ " desc") "gate-creator" 0 0 0 "" 0
      nodes = Map.fromList
        [ ("root", [ InvEntryFolder "Landmarks" "lm" 3, InvEntryFolder "Objects" "obj" 6
                   , InvEntryItem "Root Note" "root-note" 7 7 "a-root-note" "" "gate-creator" 0 0 0 "" 0 ])
        , ("lm", [ item "Zeta Beach" "i-z" "a-z", InvEntryFolder "Home" "lm-home" (-1)
                 , InvEntryItem "A Note" "i-note" 7 7 "a-note" "" "gate-creator" 0 0 0 "" 0
                 , InvEntryItem "Alpha Link" "i-link" 24 3 "i-z" "" "gate-creator" 0 0 0 "" 0 ])
        , ("lm-home", [ item "Cabin" "i-cabin" "a-cabin", InvEntryFolder "Deep" "lm-deep" (-1) ])
        -- a graph cycle back to the Landmarks folder (invNodes is a graph, not a tree)
        , ("lm-deep", [ item "Attic" "i-attic" "a-attic", InvEntryFolder "Loop" "lm" (-1) ])
        -- a Landmarks-typed folder that is NOT under the inventory root (the Library has one)
        , ("library-root", [InvEntryFolder "Landmarks" "lib-lm" 3])
        , ("lib-lm", [item "Library Spot" "i-lib" "a-lib"])
        ]
      got = serverLandmarksFrom "root" nodes
      none = serverLandmarksFrom "not-the-root" nodes
  gateAssert "landmarks.derive.folder" (slmFolder got == Just "lm")
  gateAssert "landmarks.derive.subfolders" (slmSubfolders got == ["lm-deep", "lm-home"])
  gateAssert ("landmarks.derive.rows: " ++ show [ (slName r, slAssetId r, slCategory r) | r <- slmRows got ])
    ([ (slName r, slAssetId r, slCategory r) | r <- slmRows got ]
      == [("Zeta Beach", "a-z", ""), ("Attic", "a-attic", "Home"), ("Cabin", "a-cabin", "Home")])
  gateAssert "landmarks.derive.no-folder" (slmFolder none == Nothing && null (slmRows none))

landmarksPanelFixture :: IO ()
landmarksPanelFixture = withFreshDirectory "landmarks-panel" $ \_ -> do
  guiState <- newGUIStateWith (Map.insert "Landmarks" True PanelSpec.defaultPanelState)
  inventory <- newInventoryState
  let rootU = testUuid 0x10
      lmS = uuidToString (testUuid 0x30)
      homeS = uuidToString (testUuid 0x50)
      assetA = testUuid 0x70
      assetB = testUuid 0x90
      item n i a d = InvEntryItem n i 3 3 (uuidToString a) d "gate-creator" 0 0 0 "" 0
      nodes = Map.fromList
        [ (uuidToString rootU, [InvEntryFolder "Landmarks" lmS 3])
        , (lmS, [ item "Beach" "gate-item-a" assetA "Beach Region (10, 20, 30)"
                , InvEntryFolder "Home" homeS (-1) ])
        , (homeS, [item "Cabin" "gate-item-b" assetB "Cabin Region (1, 2, 3)"])
        ]
      inBand lo width bid = bid >= fromIntegral lo && bid < fromIntegral (lo + width)
      rowButtons cmds = [ (bid, lbl) | Button bid lbl <- cmds
                                     , inBand WidgetIds.landmarkRowBase WidgetIds.landmarkRowSpan bid ]
      oldButtons cmds = [ (bid, lbl) | Button bid lbl <- cmds
                                     , inBand WidgetIds.oldBookmarkRowBase WidgetIds.oldBookmarkRowSpan bid ]
      toggles cmds = [ lbl | Button bid lbl <- cmds, bid == fromIntegral WidgetIds.oldBookmarksToggle ]
      hasText t cmds = not (null [ () | ColorText s _ _ _ <- cmds, s == t ])
      render = renderAllPanels guiState (landmarksGateContext inventory)
  writeIORef (invRootFolderId inventory) rootU
  writeIORef (invNodes inventory) nodes
  writeIORef (invFetched inventory) (Set.fromList [lmS, homeS])
  writeIORef (gsOldLocalBookmarks guiState) []
  refreshServerLandmarks guiState inventory
  cmds1 <- render
  gateAssert ("landmarks.render.rows: " ++ show (rowButtons cmds1))
    (rowButtons cmds1 == [(36500, "Beach##lm0"), (36501, "Cabin##lm1")])
  drawn <- map slName <$> readIORef (gsLandmarkRowsDrawn guiState)
  gateAssert "landmarks.render.drawn-rows" (drawn == ["Beach", "Cabin"])
  gateAssert "landmarks.render.category-header" (hasText "Home" cmds1)
  let editControls = [ bid | Button bid _ <- cmds1
                           , (bid >= 16000 && bid < 16300) || (bid >= 16400 && bid < 16800)
                             || (bid >= 24200 && bid < 24300) ]
      saveButtons = [ lbl | Button _ lbl <- cmds1, "Save Current Location" `T.isInfixOf` lbl ]
  gateAssert ("landmarks.render.no-edit-controls (C1): " ++ show editControls)
    (null editControls && null saveButtons)
  gateAssert "landmarks.render.old-section-hidden-without-file" (null (toggles cmds1))
  -- SEARCH-TP (owner 12-13): a row click SELECTS it (green "> " row, no request); the Teleport button
  -- beside "Add landmark here" sends a TeleportLandmarkRequest for the SELECTED row's ASSET id.
  -- NEG: the old click sent the request at once (this fixture's old assert: tps == [assetB] on the click).
  tpRef <- newIORef []
  searchRef <- newIORef []
  let actions = ViewerActions
        { vaTeleportLandmark = \u -> modifyIORef' tpRef (u :)
        , vaSearchMapName = \r -> modifyIORef' searchRef (r :)
        }
      teleportButtons cmds = [ lbl | Button bid lbl <- cmds, bid == fromIntegral WidgetIds.landmarkTeleport ]
  gateAssert "landmarks.render.no-pick-hint"
    (hasText "Teleport goes straight there" cmds1 && null (teleportButtons cmds1))
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked 36501]
  tpsClick <- readIORef tpRef
  lmPick <- readIORef (gsLandmarkPick guiState)
  gateAssert ("landmarks.click.selects-only: " ++ show (tpsClick, lmPick))
    (null tpsClick && lmPick == Just (PickServer "gate-item-b"))
  cmdsPicked <- render
  gateAssert ("landmarks.render.picked-row: " ++ show [ lbl | ColorButton 36501 lbl _ _ _ <- cmdsPicked ])
    ([ lbl | ColorButton 36501 lbl _ _ _ <- cmdsPicked ] == ["> Cabin##lm1"])
  gateAssert ("landmarks.render.teleport-button: " ++ show (teleportButtons cmdsPicked))
    (teleportButtons cmdsPicked == ["Teleport"] && hasText "Cabin" cmdsPicked)
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked (fromIntegral WidgetIds.landmarkTeleport)]
  tps <- readIORef tpRef
  gateAssert "landmarks.teleport.asset-id" (tps == [assetB])
  -- Owner 12-17: every row reads `name [people]  Teleport  Rename  Remove`; each row's own Teleport
  -- goes by THAT row's asset id at the click. NEG: master drew no per-row Teleport (the band is empty).
  let rowTeleports cmds = [ (bid, lbl) | ButtonCompact bid lbl <- cmds
                                       , inBand WidgetIds.landmarkRowTeleportBase WidgetIds.landmarkRowSpan bid ]
      rowOrder cmds = [ lbl | ButtonCompact _ lbl <- cmds
                            , any (`T.isInfixOf` lbl) ["##lmt", "##lmr", "##lmx"] ]
  gateAssert ("landmarks.render.row-teleport: " ++ show (rowTeleports cmds1))
    (rowTeleports cmds1 == [(45000, "Teleport##lmt0"), (45001, "Teleport##lmt1")])
  gateAssert ("landmarks.render.row-order: " ++ show (rowOrder cmds1))
    (rowOrder cmds1 == [ "Teleport##lmt0", "Rename##lmr0", "Remove##lmx0"
                       , "Teleport##lmt1", "Rename##lmr1", "Remove##lmx1" ])
  rowTpRef <- newIORef []
  handleUIEvents guiState (actions { vaTeleportLandmark = \u -> modifyIORef' rowTpRef (u :) })
    "Gate" "Resident" [ButtonClicked 45000]
  rowTps <- readIORef rowTpRef
  rowPick <- readIORef (gsLandmarkPick guiState)
  gateAssert ("landmarks.click.row-teleport: " ++ show (rowTps, rowPick))
    (rowTps == [assetA] && rowPick == Just (PickServer "gate-item-a"))
  -- The live population right beside the landmark's name: a count only when one came back, "[...]"
  -- while the first is on its way, nothing when unknown (never a made-up 0). Keyed by asset id.
  -- NEG: master never drew a count for a server landmark (no row has a region, P4 was not built).
  -- r4: a count is ColorTextAtomicExact (per-theme green / red), "[...]" stays ColorTextAtomic.
  let popItem c = case c of
        ColorTextAtomic t _ _ _      -> Just t
        ColorTextAtomicExact t _ _ _ -> Just t
        _ -> Nothing
      popTexts cmds = [ t | Just t <- map popItem cmds, t `elem` ["[7]", "[0]", "[...]"] ]
      isRowButton rid c = case c of
        Button b _ -> b == rid
        ColorButton b _ _ _ _ -> b == rid
        _ -> False
      isTooltip c = case c of { Tooltip _ -> True; _ -> False }
      besideRow rid cmds = case dropWhile (not . isRowButton rid) cmds of
        (_ : rest) -> case dropWhile isTooltip rest of
          (SameLine : c : _) -> popItem c
          _ -> Nothing
        [] -> Nothing
  gateAssert ("landmarks.render.population-none: " ++ show (popTexts cmds1)) (null (popTexts cmds1))
  writeIORef (wmsLandmarkPopulations (gsWorldMap guiState)) (Map.fromList
    [ (T.pack (uuidToString assetA), LandmarkPopulation (Just 7) Nothing False)
    , (T.pack (uuidToString assetB), LandmarkPopulation Nothing Nothing True) ])
  cmdsPop <- render
  gateAssert ("landmarks.render.population: " ++ show (popTexts cmdsPop, besideRow 36500 cmdsPop, besideRow 36501 cmdsPop))
    (popTexts cmdsPop == ["[7]", "[...]"]
     && besideRow 36500 cmdsPop == Just "[7]" && besideRow 36501 cmdsPop == Just "[...]")
  gateAssert "landmarks.render.population-pending-themed"
    (length [ () | ColorTextAtomic "[...]" _ _ _ <- cmdsPop ] == 1)
  -- r4 (owner 12-17): on EACH theme the count is drawn in that theme's green and a 0 in its red,
  -- exact (the engine skips its remap), brackets kept, one item beside the row.
  -- NEG: r3 drew ColorTextAtomic 0.2 0.95 0.35 for every count incl. 0 (no exact item at all).
  -- r4b: the theme is set the way the viewer sets it: the Preferences theme button (19060 + id)
  -- through handleUIEvents -> renderer_apply_theme, the ENGINE's value. renderAllPanels'
  -- renderMenuBar re-reads that value every frame (a bare gsUiTheme write was overwritten with the
  -- stub's 0 there: r4 QC FAIL 870bdfda7). Order 1, 2, 0: 0 is the stub's start, so a click that did
  -- not stick fails on theme 1; the three rendered pairs must also differ.
  themeSaved <- readIORef (gsUiTheme guiState)
  writeIORef (wmsLandmarkPopulations (gsWorldMap guiState)) (Map.fromList
    [ (T.pack (uuidToString assetA), LandmarkPopulation (Just 7) Nothing False)
    , (T.pack (uuidToString assetB), LandmarkPopulation (Just 0) Nothing False) ])
  let clickTheme th = handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked (19060 + fromIntegral th)]
  colorRows <- mapM (\th -> do
      clickTheme th
      cs <- render
      thAfter <- readIORef (gsUiTheme guiState)
      pure (th, thAfter, [ (t, (r, g, b)) | ColorTextAtomicExact t r g b <- cs ]
               , besideRow 36500 cs, besideRow 36501 cs)) [1, 2, 0 :: Int]
  clickTheme themeSaved
  mapM_ (\(th, _, exacts, _, _) -> putStrLn ("LANDMARKS_COLOR render theme=" ++ show th ++ " "
            ++ unwords [ T.unpack t ++ "=" ++ show c | (t, c) <- exacts ])) colorRows
  gateAssert ("landmarks.render.population-color: " ++ show colorRows)
    (and [ thAfter == th
           && exacts == [("[7]", landmarkPeopleColor th 7), ("[0]", landmarkPeopleColor th 0)]
           && b0 == Just "[7]" && b1 == Just "[0]"
         | (th, thAfter, exacts, b0, b1) <- colorRows ]
     && length (group (sort [ exacts | (_, _, exacts, _, _) <- colorRows ])) == 3)
  writeIORef (wmsLandmarkPopulations (gsWorldMap guiState))
    (Map.fromList [(T.pack (uuidToString assetA), LandmarkPopulation Nothing Nothing False)])
  cmdsUnknown <- render
  gateAssert ("landmarks.render.population-unknown-blank: " ++ show (popTexts cmdsUnknown)) (null (popTexts cmdsUnknown))
  writeIORef (wmsLandmarkPopulations (gsWorldMap guiState)) Map.empty
  writeIORef (gsLandmarkPick guiState) (Just (PickServer "gate-item-b"))
  -- G1 (owner 12-13): the panel draws "Add landmark here" and a click queues a save HERE, named after the region.
  gateAssert "landmarks.render.add-here-button"
    ([ lbl | Button bid lbl <- cmds1, bid == fromIntegral WidgetIds.landmarkAddHere ] == ["Add landmark here"])
  writeIORef (gsRegionNameCache guiState) "Gate Region"
  writeIORef (gsLandmarkCreateReq guiState) []
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked (fromIntegral WidgetIds.landmarkAddHere)]
  addReq <- readIORef (gsLandmarkCreateReq guiState)
  gateAssert ("landmarks.click.add-here: " ++ show addReq) (addReq == ["Gate Region"])
  writeIORef (gsLandmarkCreateReq guiState) []
  -- The folder still loading says so, and invents no row.
  writeIORef (invFetched inventory) Set.empty
  writeIORef (invLoading inventory) (Set.singleton lmS)
  cmdsLoading <- render
  gateAssert "landmarks.render.loading" (hasText "Loading landmarks..." cmdsLoading)
  writeIORef (invLoading inventory) Set.empty
  writeIORef (invFetched inventory) (Set.fromList [lmS, homeS])
  -- B: the old local bookmarks, collapsed until opened; TP by region + position.
  writeIORef (gsOldLocalBookmarks guiState) [Landmark "Old Pier" "Harbor Region" 12 34 8 ""]
  cmdsClosed <- render
  -- G5 L3/L4 (12-13): the old bookmarks SWITCH the top pane (one list at a time), no hover tooltip.
  gateAssert ("landmarks.old.collapsed: " ++ show (toggles cmdsClosed))
    (toggles cmdsClosed == ["Old local bookmarks (1)##lm_old"] && null (oldButtons cmdsClosed))
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked (fromIntegral WidgetIds.oldBookmarksToggle)]
  cmdsOpen <- render
  gateAssert ("landmarks.old.open: " ++ show (oldButtons cmdsOpen))
    (oldButtons cmdsOpen == [(37500, "Old Pier##lmo0")])
  gateAssert ("landmarks.old.switch: " ++ show (toggles cmdsOpen, rowButtons cmdsOpen))
    (toggles cmdsOpen == ["Back to your landmarks##lm_old"] && null (rowButtons cmdsOpen))
  -- G5 L1: each landmark's Rename + Remove sit in the row's own second column (compact, never wrapped).
  let rowActions = [ lbl | ButtonCompact _ lbl <- cmds1, "##lmr" `T.isInfixOf` lbl || "##lmx" `T.isInfixOf` lbl ]
  gateAssert ("landmarks.render.row-actions: " ++ show rowActions)
    (rowActions == ["Rename##lmr0", "Remove##lmx0", "Rename##lmr1", "Remove##lmx1"]
     && null [ () | ButtonWrap _ lbl <- cmds1, "##lmr" `T.isInfixOf` lbl || "##lmx" `T.isInfixOf` lbl ])
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked 37500]
  searchesClick <- readIORef searchRef
  oldPick <- readIORef (gsLandmarkPick guiState)
  gateAssert ("landmarks.old.click-selects-only: " ++ show (searchesClick, oldPick))
    (null searchesClick && oldPick == Just (PickOld (Landmark "Old Pier" "Harbor Region" 12 34 8 "")))
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked (fromIntegral WidgetIds.landmarkTeleport)]
  searches <- readIORef searchRef
  tpsAfter <- readIORef tpRef
  gateAssert "landmarks.old.teleport-region" (searches == ["Harbor Region"] && tpsAfter == [assetB])
  -- SEARCH-TP: teleport-history rows select; their own Teleport revisits. A click resolves against the
  -- FILTERED list the panel draws (newest first): the old click indexed the unfiltered list, so with the
  -- filter "alpha" row 0 went to Beta Isle.
  tpRegionRef <- newIORef []
  let histActions = actions { vaTeleportToRegion = \h x y z -> modifyIORef' tpRegionRef ((h, x, y, z) :) }
      teA = TeleportEntry "Alpha Isle" 10 20 30 "10:00"
      teB = TeleportEntry "Beta Isle" 40 50 60 "11:00"
  writeIORef (gsTeleportHistory guiState) (Seq.fromList [teA, teB])
  writeIORef (gsTPHistSearch guiState) "alpha"
  writeIORef (wmsRegions (gsWorldMap guiState))
    (Map.fromList [((1000, 1001), MapRegionInfo 1000 1001 "Alpha Isle" 0 0 0), ((1002, 1001), MapRegionInfo 1002 1001 "Beta Isle" 0 0 0)])
  handleUIEvents guiState histActions "Gate" "Resident" [ButtonClicked 16300]
  histClick <- readIORef tpRegionRef
  histPick <- readIORef (gsTPHistPick guiState)
  gateAssert ("landmarks.hist.click-selects-filtered-row: " ++ show (histClick, histPick))
    (null histClick && histPick == Just teA)
  cmdsHist <- render
  gateAssert "landmarks.hist.teleport-button"
    ([ lbl | Button bid lbl <- cmdsHist, bid == fromIntegral WidgetIds.tpHistTeleport ] == ["Teleport##tph"]
     && [ lbl | ColorButton 16300 lbl _ _ _ <- cmdsHist ] == ["> Alpha Isle##tph0"])
  handleUIEvents guiState histActions "Gate" "Resident" [ButtonClicked (fromIntegral WidgetIds.tpHistTeleport)]
  histTp <- readIORef tpRegionRef
  gateAssert ("landmarks.hist.teleport: " ++ show histTp) (histTp == [(gridToRegionHandle 1000 1001, 10, 20, 30)])
  -- SEARCH-TP: a quick-search landmark hit opens Landmarks (its own list, not the old bookmarks) with
  -- that landmark selected. No request.
  writeIORef (gsUniversalSearch guiState) "beach"
  modifyIORef' (gsPanelOpen guiState) (Map.insert "Landmarks" False)
  handleUIEvents guiState actions "Gate" "Resident" [ButtonClicked 22400]
  qsTps <- readIORef tpRef
  qsPick <- readIORef (gsLandmarkPick guiState)
  qsOpen <- Map.findWithDefault False "Landmarks" <$> readIORef (gsPanelOpen guiState)
  qsOld <- readIORef (gsOldBookmarksOpen guiState)
  gateAssert ("landmarks.quicksearch.opens-selected: " ++ show (qsTps, qsPick, qsOpen, qsOld))
    (qsTps == [assetB] && qsPick == Just (PickServer "gate-item-a") && qsOpen && not qsOld)
  putStrLn "SEARCH_TP_LANDMARKS_GATE PASS rows=select teleport=asset old=select+region hist=filtered-row quick-search=opens-selected"

landmarksGateContext :: InventoryState -> PanelContext
landmarksGateContext inventory = PanelContext
  { pcFrameCount = 1
  , pcFps = 60
  , pcObjectCount = 0
  , pcDrawCalls = 0
  , pcTexCount = 0
  , pcSceneObjects = []
  , pcCamPos = (128, 128, 25)
  , pcAreaSearch = Nothing
  , pcFrameMs = 16
  , pcGpuMs = 0
  , pcCpuMs = 0
  , pcTexStats = (0, 0, 0)
  , pcMeshStats = (0, 0, 0)
  , pcCulledCount = 0
  , pcTotalObjects = 0
  , pcRegionName = "gate-region"
  , pcNetStats = (0, 0, 0, 0)
  , pcNetRates = (0, 0, 0, 0)
  , pcMeshCount = 0
  , pcSculptCount = 0
  , pcAvatarCount = 0
  , pcCamFwd = (0, 1, 0)
  , pcBalance = 0
  , pcInventory = Just inventory
  , pcParcelName = "gate-parcel"
  , pcWinWidth = 1920
  , pcWinHeight = 1080
  , pcAnimStats = (0, 0, 0)
  , pcAnimPlaying = 0
  , pcRegionHandle = 0
  , pcSimAccess = 13
  }

-- Registry suite -----------------------------------------------------------

data Intent
  = FocusIntent (Float, Float, Float)
  | TeleportHomeIntent
  | TeleportLandmarkIntent Text Text  -- name, landmark ASSET id (TeleportLandmarkRequest)
  | TeleportRegionIntent Text Float Float Float
  | WearOutfitIntent Text Int
  | SaveOutfitIntent Text
  | StandIntent
  | FlyIntent
  | HoverIntent Double
  | SearchIntent SearchTab Text
  deriving (Eq, Show)

data GateHarness = GateHarness
  { ghState :: GUIState
  , ghInventory :: InventoryState
  , ghSurface :: CommandSurface
  , ghIntents :: IORef [Intent]
  }

data StateDigest = StateDigest
  { sdPanels :: [(Text, Bool)]
  , sdSlots :: [(DockSlot, Text)]
  , sdWidths :: [(DockSlot, Float)]
  , sdOutfits :: [(Text, Maybe Int)]
  , sdInventory :: [(String, [(Text, String)])]
  , sdWorn :: [String]
  , sdRecent :: [(Text, String)]
  , sdLandmarks :: [(Text, Text, Text)]
  , sdPopulations :: [(Text, Maybe Int, Bool)]
  , sdNearby :: [(Text, Text, Float, Float, Float)]
  , sdOverlay :: Bool
  , sdIntents :: [Intent]
  } deriving (Eq, Show)

newGateHarness :: IO GateHarness
newGateHarness = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  inventory <- newInventoryState
  gateHarnessFor guiState inventory

gateHarnessFor :: GUIState -> InventoryState -> IO GateHarness
gateHarnessFor guiState inventory = do
  let wornItem = InvEntryItem "Gate Jacket" "gate-worn" 5 18
        "gate-worn-asset" "Gate red jacket" "gate-creator" 0 0 100 "" 0
      recentItem = InvEntryItem "Gate Parcel" "gate-recent" 6 6
        "gate-recent-asset" "Gate recent object" "gate-creator" 0 0 200 "" 0
      gateFolder = InvEntryFolder "Gate Wardrobe" "gate-folder" 5
      -- Server outfits: My Outfits (type 48) holding one empty, already-read
      -- outfit folder (type 47), the account's only outfit.
      inventoryNodes = Map.fromList
        [ ("root", [gateFolder, wornItem, recentItem])
        , ("duplicate-path", [wornItem])
        , ("gate-system", [InvEntryFolder "My Outfits" "gate-my-outfits" 48])
        , ("gate-my-outfits", [InvEntryFolder "gate-empty" "gate-outfit" 47])
        , ("gate-outfit", [])
        ]
      inventoryIndex = buildInventoryIndex inventoryNodes
  writeIORef (invNodes inventory) inventoryNodes
  writeIORef (invFetched inventory) (Set.fromList ["gate-my-outfits", "gate-outfit"])
  writeIORef (invEverRead inventory) (skeletonFolderIds inventoryNodes)   -- every folder is read
  writeIORef (invWornState inventory)
    (markWornPending inventoryIndex wornItem emptyWornState)
  writeIORef (invRecentItems inventory) (Seq.singleton recentItem)
  -- Landmarks C1: Ellie's places are the account's Landmarks folder. The fixture tree is
  -- kept OUT of invNodes so the inventory-query oracles above are unchanged.
  writeIORef (gsServerLandmarks guiState) (serverLandmarksFrom "gate-lm-root" gateLandmarkNodes)
  writeIORef (gsOldLocalBookmarks guiState) []
  writeIORef (gsFavorites guiState) []
  writeIORef (gsRegionNameCache guiState) "Gate Region"
  writeIORef (gsParcelName guiState) "Gate Parcel"
  writeIORef (gsParcelMusicURL guiState) "https://gate.example/music"
  writeIORef (gsMusicPlaying guiState) True
  writeIORef (gsParcelMusicMuted guiState) False
  writeIORef (wmsLandmarkPopulations (gsWorldMap guiState))
    (Map.singleton "gate region" (LandmarkPopulation (Just 4) Nothing False))
  writeIORef (gsNearby guiState)
    [ NearbyAvatar "gate-self" "Gate Owner" 128 128 24
    , NearbyAvatar "gate-friend" "Gate Friend" 132 129 24
    ]
  writeIORef (gsNearbyYouIdx guiState) 0
  intentRef <- newIORef []
  let emit event = modifyIORef' intentRef (<> [event])
      wearOutfit outfit =
        emit (WearOutfitIntent (srvName outfit) (maybe 0 id (srvLinks outfit)))
      surface = mkGateCommandSurface guiState inventory
        (emit . FocusIntent)
        (emit TeleportHomeIntent)
        (\landmark -> emit (TeleportLandmarkIntent (slName landmark) (slAssetId landmark)))
        (\region x y z -> emit (TeleportRegionIntent region x y z))
        wearOutfit
        (\name -> emit (SaveOutfitIntent name) >> pure True)
        (emit StandIntent)
        (emit FlyIntent >> pure True)
        (emit . HoverIntent)
        (\tab wanted -> emit (SearchIntent tab wanted))
  pure GateHarness
    { ghState = guiState
    , ghInventory = inventory
    , ghSurface = surface
    , ghIntents = intentRef
    }

-- | Landmarks C1 fixture for Ellie: an account Landmarks folder (type 3 under the root)
-- with two sub-folders, one landmark each. Descriptions are the "Region (x, y, z)" text
-- the sim gives a new landmark.
gateLandmarkNodes :: Map.Map String [InvEntry]
gateLandmarkNodes = Map.fromList
  [ ("gate-lm-root", [InvEntryFolder "Landmarks" "gate-lm-folder" 3])
  , ("gate-lm-folder", [ InvEntryFolder "Home" "gate-lm-home" (-1)
                       , InvEntryFolder "Other" "gate-lm-other" (-1) ])
  , ("gate-lm-home", [gateLandmarkItem "Gate Home" "gate-lm-home-item" "gate-lm-home-asset" "Gate Region (64, 96, 32)"])
  , ("gate-lm-other", [gateLandmarkItem "Quiet Lookout" "gate-lm-quiet-item" "gate-lm-quiet-asset" "Quiet Region (32, 48, 20)"])
  ]

gateLandmarkItem :: String -> String -> String -> String -> InvEntry
gateLandmarkItem name itemId assetId desc =
  InvEntryItem name itemId 3 3 assetId desc "gate-creator" 0 0 0 "" 0

stateDigest :: GateHarness -> IO StateDigest
stateDigest harness = do
  panels <- Map.toList <$> readIORef (gsPanelOpen (ghState harness))
  dockLayout <- readIORef (gsDockLayout (ghState harness))
  nodes <- readIORef (invNodes (ghInventory harness))
  outfits <- serverOutfitRows nodes <$> readIORef (invFetched (ghInventory harness))
  worn <- Set.toAscList . wornStateBaseIds
    <$> readIORef (invWornState (ghInventory harness))
  recent <- toList <$> readIORef (invRecentItems (ghInventory harness))
  landmarks <- slmRows <$> readIORef (gsServerLandmarks (ghState harness))
  populations <- readIORef (wmsLandmarkPopulations (gsWorldMap (ghState harness)))
  nearby <- readIORef (gsNearby (ghState harness))
  overlay <- readIORef (gsChatOverlay (ghState harness))
  intents <- readIORef (ghIntents harness)
  pure StateDigest
    { sdPanels = panels
    , sdSlots = Map.toList (dlSlots dockLayout)
    , sdWidths = Map.toList (dlSlotShares dockLayout)
    , sdOutfits = [(srvName outfit, srvLinks outfit) | outfit <- outfits]
    , sdInventory =
        [ (folder, [(entryKind entry, ieName entry) | entry <- entries])
        | (folder, entries) <- Map.toAscList nodes
        ]
    , sdWorn = worn
    , sdRecent = [(entryKind entry, ieName entry) | entry <- recent]
    , sdLandmarks =
        [ (slName landmark, slAssetId landmark, slCategory landmark)
        | landmark <- landmarks
        ]
    , sdPopulations =
        [ (region, lmpCount population, lmpRefreshing population)
        | (region, population) <- Map.toAscList populations
        ]
    , sdNearby =
        [ (naUUID avatar, naName avatar, naX avatar, naY avatar, naZ avatar)
        | avatar <- nearby
        ]
    , sdOverlay = overlay
    , sdIntents = intents
    }
  where
    entryKind InvEntryFolder{} = "folder"
    entryKind InvEntryItem{} = "item"

-- If CmdClass ever gains a constructor, -Werror=incomplete-patterns makes this
-- static safety assertion fail at compile time.
classIsAllowed :: CmdClass -> Bool
classIsAllowed SELF = True
classIsAllowed WORLD_VISIBLE = True

registrySuite :: IO ()
registrySuite = do
  let registryDoc = describeRegistry
      commandDocs = registryCommands registryDoc
      queryDocs = registryQueries registryDoc
      commandNames = map commandDocName commandDocs
      queryNames = map queryDocName queryDocs
  gateAssert "registry schema" (registrySchema registryDoc == "m31-registry/v1")
  gateAssert "duplicate described command" (null (duplicates commandNames))
  gateAssert "duplicate described query" (null (duplicates queryNames))
  gateAssert "static CmdClass allow-list" (all (classIsAllowed . commandDocClass) commandDocs)
  forM_ commandDocs validateCommandDoc
  forM_ queryDocs validateQueryDoc

  let json1 = describeRegistryJSON
      json2 = describeRegistryJSON
      lowered = BSC.map toAsciiLower json1
      forbidden =
        [ "\"class\":\"outward\""
        , "chat.send"
        , "im.send"
        , "inventory.give"
        , "money.pay"
        , "friend.offer"
        , "group.invite"
        , "avatar.eject"
        , "avatar.freeze"
        , "estate.ban"
        , "tp.offer"
        ]
  gateAssert "registry JSON is not byte-stable" (json1 == json2)
  gateAssert "registry JSON top-level key order" ("{\"commands\":" `BS.isPrefixOf` json1)
  case Aeson.eitherDecodeStrict' json1 :: Either String Aeson.Value of
    Left reason -> throwIO (GateFailure ("registry JSON decode: " ++ reason))
    Right _ -> pure ()
  forM_ forbidden $ \token ->
    gateAssert ("forbidden outward/social registry verb: " ++ BSC.unpack token)
      (not (token `BS.isInfixOf` lowered))

  lookedCommands <- forM commandDocs $ \doc -> do
    lookedDoc <- maybe
      (throwIO (GateFailure ("command lookup missed " ++ T.unpack (commandDocName doc))))
      pure
      (lookupCommandDoc (commandDocName doc))
    gateAssert ("command describe/lookup drift: " ++ T.unpack (commandDocName doc))
      (lookedDoc == doc)
    harness <- newGateHarness
    result <- runCommand (ghSurface harness) (commandDocName doc) (commandDocFixtureArgs doc)
    assertValidCommand doc result
    assertWiredCommandBehavior harness doc result
    pure (commandDocName doc)

  lookedQueries <- forM queryDocs $ \doc -> do
    lookedDoc <- maybe
      (throwIO (GateFailure ("query lookup missed " ++ T.unpack (queryDocName doc))))
      pure
      (lookupQueryDoc (queryDocName doc))
    gateAssert ("query describe/lookup drift: " ++ T.unpack (queryDocName doc))
      (lookedDoc == doc)
    harness <- newGateHarness
    before <- stateDigest harness
    result <- runQuery (ghSurface harness) (queryDocName doc) (queryDocFixtureArgs doc)
    after <- stateDigest harness
    assertValidQuery doc result
    gateAssert ("query mutated state: " ++ T.unpack (queryDocName doc)) (before == after)
    assertWiredQueryBehavior doc result
    pure (queryDocName doc)

  gateAssert "command coverage equation"
    (commandNames == lookedCommands)
  gateAssert "query coverage equation"
    (queryNames == lookedQueries)

  let providerDoc = describeProviderRegistry
      providerCommandDocs = registryCommands providerDoc
      providerQueryDocs = registryQueries providerDoc
      expectedProviderCommandDocs =
        [ doc
        | doc <- commandDocs
        , lookupProviderCommandDoc (commandDocName doc) == Just doc
        ]
      expectedProviderQueryDocs =
        [ doc
        | doc <- queryDocs
        , lookupProviderQueryDoc (queryDocName doc) == Just doc
        ]
  gateAssert "provider command projection/lookup equation"
    (providerCommandDocs == expectedProviderCommandDocs)
  gateAssert "provider query projection/lookup equation"
    (providerQueryDocs == expectedProviderQueryDocs)
  invokedProviderCommands <- forM providerCommandDocs $ \doc -> do
    lookedDoc <- maybe
      (throwIO (GateFailure
        ("provider command lookup missed " ++ T.unpack (commandDocName doc))))
      pure
      (lookupProviderCommandDoc (commandDocName doc))
    gateAssert
      ("provider command describe/lookup drift: " ++ T.unpack (commandDocName doc))
      (lookedDoc == doc)
    harness <- newGateHarness
    result <- runCommand (ghSurface harness) (commandDocName doc)
      (commandDocFixtureArgs doc)
    assertValidCommand doc result
    pure (commandDocName doc)
  invokedProviderQueries <- forM providerQueryDocs $ \doc -> do
    lookedDoc <- maybe
      (throwIO (GateFailure
        ("provider query lookup missed " ++ T.unpack (queryDocName doc))))
      pure
      (lookupProviderQueryDoc (queryDocName doc))
    gateAssert
      ("provider query describe/lookup drift: " ++ T.unpack (queryDocName doc))
      (lookedDoc == doc)
    harness <- newGateHarness
    before <- stateDigest harness
    result <- runQuery (ghSurface harness) (queryDocName doc)
      (queryDocFixtureArgs doc)
    after <- stateDigest harness
    assertValidQuery doc result
    gateAssert ("provider query mutated state: " ++ T.unpack (queryDocName doc))
      (before == after)
    pure (queryDocName doc)
  gateAssert "provider command described/lookup/invoked equation"
    (map commandDocName providerCommandDocs == invokedProviderCommands)
  gateAssert "provider query described/lookup/invoked equation"
    (map queryDocName providerQueryDocs == invokedProviderQueries)
  putStrLn $ "COVERAGE commands described=" ++ show (length commandNames)
    ++ " looked_up=" ++ show (length lookedCommands)
    ++ " valid=" ++ show (length commandDocs)
    ++ " equal=" ++ show (commandNames == lookedCommands
      && length commandNames == length commandDocs)
  putStrLn $ "COVERAGE queries described=" ++ show (length queryNames)
    ++ " looked_up=" ++ show (length lookedQueries)
    ++ " valid=" ++ show (length queryDocs)
    ++ " equal=" ++ show (queryNames == lookedQueries
      && length queryNames == length queryDocs)
  putStrLn $ "PROVIDER_COVERAGE commands described="
    ++ show (length providerCommandDocs)
    ++ " looked_up=" ++ show (length expectedProviderCommandDocs)
    ++ " invoked=" ++ show (length invokedProviderCommands)
    ++ " equal=" ++ show (providerCommandDocs == expectedProviderCommandDocs
      && map commandDocName providerCommandDocs == invokedProviderCommands)
  putStrLn $ "PROVIDER_COVERAGE queries described="
    ++ show (length providerQueryDocs)
    ++ " looked_up=" ++ show (length expectedProviderQueryDocs)
    ++ " invoked=" ++ show (length invokedProviderQueries)
    ++ " equal=" ++ show (providerQueryDocs == expectedProviderQueryDocs
      && map queryDocName providerQueryDocs == invokedProviderQueries)
  putStrLn $ "STATUS commands wired=" ++ show (countStatus Wired (map commandDocStatus commandDocs))
    ++ " expected_stub=" ++ show (countStatus ExpectedStub (map commandDocStatus commandDocs))
    ++ " fixture_only=" ++ show (countStatus FixtureOnly (map commandDocStatus commandDocs))
  putStrLn $ "STATUS queries wired=" ++ show (countStatus Wired (map queryDocStatus queryDocs))
    ++ " expected_stub=" ++ show (countStatus ExpectedStub (map queryDocStatus queryDocs))
    ++ " fixture_only=" ++ show (countStatus FixtureOnly (map queryDocStatus queryDocs))

  forM_ commandDocs exerciseCommandNegatives
  forM_ queryDocs exerciseQueryNegatives
  exerciseUnknownNames
  putStrLn "REGISTRY_NEGATIVES missing duplicate wrong_constructor enum_or_range unexpected unknown = PASS"

-- Ellie v2 offline gate ----------------------------------------------------

-- | [UIHIDDEN] What brings a hidden UI back by itself, and when the line at the start goes.
uiHiddenRuleRows :: IO ()
uiHiddenRuleRows = do
  let seen q w n = Away.UiSeen (map T.pack q) (Set.fromList (map T.pack w)) (Set.fromList n)
      h = Away.UiHidden 100 (seen [] ["Friends", "Help"] [7]) False (pure ())
      rule now covered s = case Away.uiRule now covered s h of
        Away.UiBack _ -> "back"
        Away.UiHint -> "line"
        Away.UiNothing -> "nothing"
        Away.UiAll -> "all"
      cases =
        [ ("right after the key", rule 100 False (seen [] ["Friends", "Help"] [7]), "line")
        , ("after 1.9 seconds", rule 101.9 False (seen [] ["Friends"] []), "line")
        , ("after 2.1 seconds", rule 102.1 False (seen [] ["Friends", "Help"] [7]), "nothing")
        , ("the teleport screen or a consent page", rule 110 True (seen [] ["Friends"] []), "back")
        , ("a question", rule 110 False (seen ["a payment"] ["Friends"] []), "back")
        , ("a question in the first two seconds", rule 100.5 False (seen ["a payment"] ["Friends"] []), "back")
        , ("a new window", rule 110 False (seen [] ["Friends", "Map"] []), "back")
        , ("a new note with buttons", rule 110 False (seen [] ["Friends"] [7, 8]), "back")
        , ("a window and a note went away", rule 110 False (seen [] [] []), "nothing") ] :: [(String, String, String)]
  forM_ cases $ \(name, got, want) -> gateAssert ("UIHIDDEN rule, " ++ name ++ ": " ++ got) (got == want)
  -- AltGr (Ctrl + Alt) types a letter, F11 saves the picture, the arrows walk: they leave the UI away.
  gateAssert "UIHIDDEN: the list of keys that bring the UI back"
    ([Away.keyNeedsUi c a k | (c, a, k) <- [(True, False, 0x45), (True, True, 0x45), (False, False, 0x45), (False, False, 0x0D)
       , (False, False, 0x7A), (False, False, 0x26), (True, False, 0x26)]] == [True, False, False, True, False, False, False])
  -- What a frame builds: (the whole list, only what "My avatar" does without its window), for "nothing is due", "a list is
  -- due" and "the next one has to be sent anew".
  gateAssert "UIHIDDEN: what a frame builds while the UI is there, going and hidden"
    ([Away.uiBuild part due anew | part <- [Away.UiAll, Away.UiHint, Away.UiNothing], (due, anew) <- [(False, False), (True, False), (False, True)]]
      == [ (False, False), (True, False), (True, False), (False, False), (False, True), (False, False), (False, False), (False, True), (False, False) ])
  putStrLn ("CHECK UIHIDDEN PASS rules=" ++ show (length cases))

ellieSuite :: FilePath -> IO ()
ellieSuite root = do
  let fullJSON = describeRegistryJSON
      providerJSON = describeProviderRegistryJSON
      excluded =
        [ "outfit.wear", "outfit.save", "item.wear", "item.takeoff"
        , "ui.prefs.set", "avatar.sit"
        , "avatar.stand", "avatar.fly", "avatar.hover"
        ]
  -- Music off means no connection (Viewer.MusicSwitch): the rule, and the MUS click. The worker's side with a real
  -- music server is the test suite music-switch.
  forM_
    [ ("off, a land with music", musicOrder True "" "a", MusicEnd)
    , ("off, a land without music", musicOrder True "" "", MusicEnd)
    , ("on, a land with music", musicOrder False "" "a", MusicPlay)
    , ("on, no address (a parcel border)", musicOrder False "" "", MusicLeave)
    , ("stopped, the same address", musicOrder False "a" "a", MusicEnd)
    , ("stopped, no address", musicOrder False "a" "", MusicLeave)
    , ("stopped, another address", musicOrder False "a" "b", MusicPlay)
    ] $ \(label, got, want) -> gateAssert ("music rule: " ++ label) (got == want)
  musicWiringRows root
  let reply sq = llsdMap [("ParcelData", llsdArray
        [llsdMap (("LocalID", LLSDInteger 7) : [("SequenceID", LLSDInteger n) | Just n <- [sq]])])]
  forM_
    [ ("asked for by position", Just (-10000), True), ("sent by the region itself", Just 0, True)
    , ("sent by the region itself, later", Just 41, True), ("our own tag", Just (-20001), True), ("no number", Nothing, True)
    , ("bumped into: not in the group", Just (-20000), False), ("bumped into: banned", Just (-30000), False)
    , ("bumped into: not on the list", Just (-40000), False)
    ] $ \(label, sq, want) -> gateAssert ("parcel reply is about the own land: " ++ label) (replyIsOwnLand (reply sq) == want)
  do
    here <- newGUIStateWith PanelSpec.defaultPanelState
    writeIORef (gsParcelMusicMuted here) False
    musicEvent here Nothing (ButtonClicked 7012)
    readIORef (gsParcelMusicMuted here) >>= gateAssert "MUS switches music off"
    next <- newGUIStateWith PanelSpec.defaultPanelState
    writeIORef (gsParcelMusicMuted next) False
    loadPreferences next "preferences.txt"
    readIORef (gsParcelMusicMuted next) >>= gateAssert "MUS off is saved at the click, not at the end of the session"
  busyStartRows
  gateAssert "provider projection aliases full registry" (providerJSON /= fullJSON)
  gateAssert "provider projection lost tp.home" ("tp.home" `BSC.isInfixOf` providerJSON)
  gateAssert "provider projection lost tp.landmark"
    ("tp.landmark" `BSC.isInfixOf` providerJSON)
  gateAssert "provider projection lost tp.region"
    ("tp.region" `BSC.isInfixOf` providerJSON)
  forM_
    [ "inv.search", "inv.worn", "inv.recent", "outfit.list"
    , "landmark.list", "region.population", "nearby.avatars", "place.here", "parcel.music"
    ] $ \name -> gateAssert ("provider projection lost query " ++ BSC.unpack name)
      (name `BSC.isInfixOf` providerJSON)
  forM_ excluded $ \name ->
    gateAssert ("provider projection exposed " ++ BSC.unpack name)
      (not (name `BSC.isInfixOf` providerJSON))
  gateAssert "full M31 registry was narrowed"
    (all (`BSC.isInfixOf` fullJSON) excluded)

  commandSource <- readFile (root </> "src" </> "Viewer" </> "CommandSurface.hs")
  let exportBlock = takeWhile (not . isInfixOf ") where") (lines commandSource)
      forbiddenExports =
        [ "Command(..)", "Query(..)", "CmdAdapters(..)", "CmdEnv"
        , "commandRegistry", "queryRegistry", "mkCmdEnv", "mkGateCmdEnv"
        ]
  forM_ forbiddenExports $ \token ->
    gateAssert ("public command boundary exports " ++ token)
      (not (any (isInfixOf token) exportBlock))
  workerSource <- readFile (root </> "src" </> "Viewer" </> "Ellie" </> "Worker.hs")
  ellieSource <- readFile (root </> "src" </> "Viewer" </> "Ellie.hs")
  ellieTypesSource <- readFile (root </> "src" </> "Viewer" </> "Ellie" </> "Types.hs")
  gateAssert "provider worker imports command surface"
    (not ("Viewer.CommandSurface" `isInfixOf` workerSource))
  gateAssert "provider worker imports GUI state"
    (not ("Viewer.GUI" `isInfixOf` workerSource))
  gateAssert "Ellie provider path uses System.Timeout"
    (all (not . isInfixOf "System.Timeout")
      [ellieSource, ellieTypesSource, workerSource])
  viewerInitSource <- readFile
    (root </> "src" </> "Viewer" </> "Frame" </> "ViewerStateInit.hs")
  gateAssert "production startup does not prime Ellie provider"
    ("initializeEllieProvider (gsEllie guiState)" `isInfixOf` viewerInitSource)
  gateAssert "provider worker does not NF-force ingress"
    ("evaluate . force $ EllieIngress" `isInfixOf` workerSource)
  gateAssert "provider worker drops bounded ingress"
    (not ("isFullTBQueue" `isInfixOf` workerSource))

  providerAdapterSuite providerJSON

  gateAssert "Ctrl+E still reaches movement setKey"
    (not (movementKeyAllowed True False 0x45))
  gateAssert "plain E movement was disabled"
    (movementKeyAllowed False False 0x45)
  -- [KEYS5] the 5 SL movement keys (paper KEYS5 r2 + Envy ruling 12-09), pure rows.
  -- Keys: Up 0x26, Down 0x28, Left 0x25, Right 0x27, Home 0x24, C 0x43.
  let keysSet k = setKey k True defaultInput
      keysUnset k = setKey k False (setKey k True defaultInput)
  gateAssert "KEYS5 Up did not set forward" (KeysCam.isForward (keysSet 0x26))
  gateAssert "KEYS5 Down did not set back" (KeysCam.isBack (keysSet 0x28))
  gateAssert "KEYS5 Left did not set turn-left" (KeysCam.isLeft (keysSet 0x25))
  gateAssert "KEYS5 Right did not set turn-right" (KeysCam.isRight (keysSet 0x27))
  gateAssert "KEYS5 C did not set down" (KeysCam.isDown (keysSet 0x43))
  gateAssert "KEYS5 a key-up did not clear Up / Down / Left / Right / C"
    (not (KeysCam.isForward (keysUnset 0x26)) && not (KeysCam.isBack (keysUnset 0x28))
     && not (KeysCam.isLeft (keysUnset 0x25)) && not (KeysCam.isRight (keysUnset 0x27))
     && not (KeysCam.isDown (keysUnset 0x43)))
  gateAssert "KEYS5 Ctrl + Up / Down / Left / Right / Home / C reached movement"
    (not (any (movementKeyAllowed True False) [0x26, 0x28, 0x25, 0x27, 0x24, 0x43]))
  gateAssert "KEYS5 bare Up / Down / Left / Right / Home / C was blocked"
    (all (movementKeyAllowed False False) [0x26, 0x28, 0x25, 0x27, 0x24, 0x43])
  [wndSrc, engineSrc, specSrc] <- mapM (readFile . (root </>))
    ["src/Viewer/WndProc.hs", "engine/renderer_c_api.cpp", "src/Viewer/GUI/PanelSpec.hs"]
  gateAssert "WndProc passes keys to the panels without asking keptFromPanels"
    ("handled <- if keptFromPanels msg wParam lParam (wk /= 0)" `isInfixOf` wndSrc)
  gateAssert "a menu's title changed on one side only: the arrows are dead in that menu"
    (and [show title `isInfixOf` src | title <- ["Menu##hs_gamemenu", "##ctx_menu"], src <- [engineSrc, specSrc]])
  -- Which presses the panels don't see. Esc 0x1B, Page Up 0x21, Page Down 0x22, Home 0x24, arrows 0x25..0x28; WM_KEYDOWN
  -- 0x100, WM_KEYUP 0x101, WM_SYSKEYDOWN 0x104, WM_SYSKEYUP 0x105; lParam bit 30 = the key was already down.
  let walkKeys = [0x1B, 0x21, 0x22, 0x24, 0x25, 0x26, 0x27, 0x28]
  gateAssert "a walk after a click on a panel reached the panel"
    (and [keptFromPanels m k 0 False | m <- [0x100, 0x104], k <- walkKeys])
  gateAssert "an arrow did not reach a panel that uses keys"
    (not (or [keptFromPanels m k 0 True | m <- [0x100, 0x104], k <- walkKeys]))
  gateAssert "a key held while walking moved over to the panels"
    (all (\k -> keptFromPanels 0x100 k 0x40000000 True) walkKeys)
  gateAssert "a release did not reach the panels: the key sticks there"
    (not (or [keptFromPanels m k l u | m <- [0x101, 0x105], k <- walkKeys, l <- [0, 0x40000000], u <- [False, True]]))
  gateAssert "another key or message was kept from the panels"
    (not (or [keptFromPanels m k 0 False | m <- [0x100, 0x102, 0x104, 0x200], k <- [0 .. 0xFE], m > 0x104 || m == 0x102
             || k `notElem` walkKeys]))
  -- NEG: setKey alone DOES set down for C, so the Ctrl gate above is what stops Ctrl+C crouching.
  gateAssert "KEYS5 NEG setKey C alone did not set down (the Ctrl+C row would prove nothing)"
    (KeysCam.isDown (setKey 0x43 True defaultInput))
  gateAssert "KEYS5 [KEYMOVE] labels"
    (map keyMoveLabel [0x26, 0x28, 0x25, 0x27, 0x43, 0x57]
       == [ Just "Up -> isForward", Just "Down -> isBack", Just "Left -> isLeft", Just "Right -> isRight"
          , Just "C -> isDown", Nothing ])
  let qpf = 10000000 :: Int64   -- QPC ticks per second (10 MHz, what Windows reports)
  gateAssert "KEYS5 Page Up held 499 ms took off" (not (takeOffDue False 1 (1 + 4990000) qpf))
  gateAssert "KEYS5 Page Up held 500 ms did not take off" (takeOffDue False 1 (1 + 5000000) qpf)
  gateAssert "KEYS5 a Page Up hold while flying took off again" (not (takeOffDue True 1 (1 + 9000000) qpf))
  gateAssert "KEYS5 a Page Up repeat with no stamp took off" (not (takeOffDue False 0 9000000 qpf))
  -- W three times = auto-run (owner 2026-11-09): Viewer.AutoRun.wTapStep over (stopped, chained) taps.
  let wChain = foldl (\(n, fires) (stopped, chained) ->
                        let (n', fired) = wTapStep stopped chained n in (n', fires ++ [fired]))
                     (0 :: Int, [] :: [Bool])
  gateAssert "W x3 did not turn auto-run on at the third tap"
    (wChain [(False, False), (False, True), (False, True)] == (0, [False, False, True]))
  gateAssert "W x2 (run while held) turned auto-run on"
    (snd (wChain [(False, False), (False, True)]) == [False, False])
  gateAssert "a W tap after 500 ms did not start a new chain"
    (snd (wChain [(False, False), (False, False), (False, True)]) == [False, False, False])
  gateAssert "the W press that stopped auto-run counted toward W x3"
    (snd (wChain [(True, False), (False, True), (False, True), (False, True)]) == [False, False, False, True])
  gateAssert "a fourth quick W (it stops auto-run) did not reset the chain"
    (wChain [(False, False), (False, True), (False, True), (True, True)] == (0, [False, False, True, False]))
  -- Esc rows (review F5, 2026-11-10): the REAL window procedure gets an Esc key-down while a menu or confirm is up.
  -- It must close it (like its Cancel), disarm an armed first Esc, and not quit. Renderer not ready = no ImGui
  -- forwarding (no text focus); the close path runs before any foreground-window test, so no window is needed.
  escHarness <- newGateHarness
  let gsE = ghState escHarness
  escRunning <- newIORef True
  escTimer <- newIORef (1, 1000000)
  escProc <- do
    rReady <- newIORef False
    inp <- newIORef defaultInput
    udp <- newIORef Nothing
    pick <- newIORef Nothing
    cam <- newIORef (error "gate: the Esc path never reads the camera")
    gui <- newIORef (Just gsE)
    flying <- newIORef False
    rPick <- newIORef Nothing
    rStart <- newIORef Nothing
    rFirst <- newIORef Nothing
    lFirst <- newIORef Nothing
    lastW <- newIORef 0
    runMode <- newIORef False
    dblPick <- newIORef Nothing
    bDump <- newIORef False
    oDump <- newIORef False
    rPaused <- newIORef False
    rStep <- newIORef 0
    fAdv <- newIORef 0
    pure (makeWndProc rReady escRunning inp udp pick cam escTimer gui flying rPick rStart rFirst lFirst lastW
                      runMode dblPick bDump oDump rPaused rStep fAdv False)
  let escRow name setUp isClosed = do
        writeIORef escTimer (1, 1000000)    -- a first Esc is armed
        setUp
        _ <- escProc nullPtr 0x0100 0x1B 0x00010001    -- WM_KEYDOWN, VK_ESCAPE, a fresh press
        closed <- isClosed
        (armedAt, _) <- readIORef escTimer
        running <- readIORef escRunning
        gateAssert ("Esc did not close the " ++ name) closed
        gateAssert ("the Esc that closed the " ++ name ++ " left the double-Esc quit armed") (armedAt == 0)
        gateAssert ("Esc with the " ++ name ++ " up quit the viewer") running
  escRow "inventory item menu"
    (writeIORef (gsInvContextMenu gsE) (Just (InvEntryFolder "Esc gate" "esc-gate" (-1))))
    (isNothing <$> readIORef (gsInvContextMenu gsE))
  escRow "Empty Trash confirm"
    (writeIORef (gsInvTrashConfirm gsE) (Just 3))
    (isNothing <$> readIORef (gsInvTrashConfirm gsE))
  escRow "group Leave confirm"
    (writeIORef (gsGroupLeaveConfirm gsE) (Just "esc-gate-group"))
    (isNothing <$> readIORef (gsGroupLeaveConfirm gsE))
  -- [ESCHELD] A key that is held down: Windows repeats it (lParam bit 30). Only the press itself counts. The repeats of Esc
  -- opened the log-out question and answered it, half a second after the press. The menu opens only for the window in
  -- front, so the presses name whatever window that is.
  let heldKey k lp = getForegroundWindow >>= \front -> () <$ escProc front 0x0100 k lp
      repeats k = mapM_ (const (heldKey k 0x40010001)) [1 .. 31 :: Int]
      escState = (,,) <$> (Map.findWithDefault False "GameMenu" <$> readIORef (gsPanelOpen gsE))
                      <*> readIORef (gsLogoutConfirmOpen gsE) <*> readIORef escRunning
  writeIORef escTimer (0, 10000000)
  heldKey 0x1B 0x00010001
  escFirst <- escState
  repeats 0x1B
  escHeld <- escState
  heldKey 0x1B 0x00010001
  escAgain <- escState
  repeats 0x1B
  escHeldAgain <- escState
  writeIORef escRunning True
  writeIORef (gsLogoutConfirmOpen gsE) False
  modifyIORef' (gsPanelOpen gsE) (Map.insert "GameMenu" False)
  gateAssert ("ESCHELD witness: one press of Esc did not open the menu: " ++ show escFirst) (escFirst == (True, False, True))
  gateAssert ("ESCHELD: Esc held down went on to the log-out question or logged out: " ++ show escHeld) (escHeld == escFirst)
  gateAssert ("ESCHELD witness: a second press did not ask about logging out: " ++ show escAgain)
    (escAgain == (False, True, True))
  gateAssert ("ESCHELD: Esc held down on the log-out question logged out: " ++ show escHeldAgain) (escHeldAgain == escAgain)
  -- [ESC-PICTURE] Behind the teleport picture nobody sees the menu or the log-out question: three presses of Esc in a slow
  -- teleport logged the person out. Now they open nothing, and a question that was open already is not answered.
  let press k = heldKey k 0x00010001
      atRest ask = do
        writeIORef escTimer (0, 10000000)
        writeIORef escRunning True
        writeIORef (gsLogoutConfirmOpen gsE) ask
        modifyIORef' (gsPanelOpen gsE) (Map.insert "GameMenu" False)
      under flags ask keys = do
        atRest ask
        splashFlagsForTest flags
        mapM_ press keys `finally` splashFlagsForTest (False, False, False, False)
        escState
      behind = under (False, False, True, True)   -- the render thread draws the teleport picture
  escBehind <- behind False [0x1B, 0x1B, 0x1B]
  enterBehind <- behind False [0x1B, 0x1B, 0x0D]
  askBehind <- behind True [0x1B, 0x0D]
  -- The first login's picture is the splash window itself, and no teleport.
  escLaunch <- under (True, True, False, False) False [0x1B, 0x1B, 0x1B]
  -- A refused teleport asks for the window; when the splash thread has stalled it never shows, and nobody takes the wish back.
  escRefused <- under (False, True, False, True) False [0x1B, 0x1B]
  -- The splash thread dies with its window on the screen: Windows takes the window, so Esc must work again.
  atRest False
  splashFlagsForTest (True, True, False, False)
  splashThreadGone "this is the Gate's ESC-PICTURE row, not a fault"
  mapM_ press [0x1B, 0x1B] `finally` splashFlagsForTest (False, False, False, False)
  escGone <- escState
  atRest False
  mapM_ press [0x1B, 0x1B]
  escSeen <- escState
  atRest False
  gateAssert ("ESC-PICTURE: Esc three times behind the teleport picture: " ++ show escBehind) (escBehind == (False, False, True))
  gateAssert ("ESC-PICTURE: Esc, Esc, Enter behind the teleport picture: " ++ show enterBehind) (enterBehind == (False, False, True))
  gateAssert ("ESC-PICTURE: a key behind the picture answered the log-out question: " ++ show askBehind) (askBehind == (False, True, True))
  gateAssert ("ESC-PICTURE: Esc three times behind the first login's picture: " ++ show escLaunch) (escLaunch == (False, False, True))
  gateAssert ("ESC-PICTURE: no picture on the screen must not take Esc away (a refused teleport's never came up, the splash thread died): "
              ++ show (escRefused, escGone))
    ((escRefused, escGone) == ((False, True, True), (False, True, True)))
  gateAssert ("ESC-PICTURE witness: without the picture Esc, Esc must ask about logging out: " ++ show escSeen)
    (escSeen == (False, True, True))
  writeIORef (gsCommandsOpen gsE) False
  heldKey 0x70 0x00010001                                         -- F1, the controls card
  cardFirst <- readIORef (gsCommandsOpen gsE)
  repeats 0x70
  cardHeld <- readIORef (gsCommandsOpen gsE)
  writeIORef (gsCommandsOpen gsE) False
  gateAssert "ESCHELD witness: F1 did not open the controls card" cardFirst
  gateAssert "ESCHELD: F1 held down closed the controls card again" cardHeld
  let nearbyOpen = Map.findWithDefault False "Nearby" <$> readIORef (gsPanelOpen gsE)
  modifyIORef' (gsPanelOpen gsE) (Map.insert "Nearby" False)
  heldKey 0x11 0x00010001                                         -- Ctrl + N, the list of people nearby
  heldKey 0x4E 0x00010001
  nearbyFirst <- nearbyOpen
  repeats 0x4E
  nearbyHeld <- nearbyOpen
  _ <- escProc nullPtr 0x0101 0x4E 0xC0010001                     -- WM_KEYUP
  _ <- escProc nullPtr 0x0101 0x11 0xC0010001
  modifyIORef' (gsPanelOpen gsE) (Map.insert "Nearby" False)
  gateAssert "ESCHELD witness: Ctrl + N did not open the list of people nearby" nearbyFirst
  gateAssert "ESCHELD: Ctrl + N held down closed it again" nearbyHeld
  -- [KEYS5] the REAL window procedure with posted keys (renderer not ready = no text focus, as above).
  keysInp <- newIORef defaultInput
  keysFlying <- newIORef False
  keysLastW <- newIORef 0
  keysRunning <- newIORef True
  keysUdp <- newIORef Nothing
  keysCam <- newIORef (error "gate: the KEYS5 rows never read the camera")
  keysProc <- do
    rReady <- newIORef False
    keysTimer <- newIORef (0, 1000000)
    pick <- newIORef Nothing
    gui <- newIORef (Just gsE)
    rPick <- newIORef Nothing
    rStart <- newIORef Nothing
    rFirst <- newIORef Nothing
    lFirst <- newIORef Nothing
    runMode <- newIORef False
    dblPick <- newIORef Nothing
    bDump <- newIORef False
    oDump <- newIORef False
    rPaused <- newIORef False
    rStep <- newIORef 0
    fAdv <- newIORef 0
    pure (makeWndProc rReady keysRunning keysInp keysUdp pick keysCam keysTimer gui keysFlying rPick rStart rFirst lFirst
                      keysLastW runMode dblPick bDump oDump rPaused rStep fAdv False)
  let keyDown k = () <$ keysProc nullPtr 0x0100 k 0x00000001     -- WM_KEYDOWN, a fresh press
      keyRepeat k = () <$ keysProc nullPtr 0x0100 k 0x40000001   -- WM_KEYDOWN, an autorepeat (bit 30)
      keyUp k = () <$ keysProc nullPtr 0x0101 k 0xC0000001       -- WM_KEYUP
      keysHeld f = f <$> readIORef keysInp
  keyDown 0x26
  upOn <- keysHeld KeysCam.isForward
  keyUp 0x26
  upOff <- keysHeld KeysCam.isForward
  gateAssert "KEYS5 real proc: Up did not walk forward, or its key-up did not stop it" (upOn && not upOff)
  keyDown 0x25
  leftOn <- keysHeld KeysCam.isLeft
  keyUp 0x25
  leftOff <- keysHeld KeysCam.isLeft
  gateAssert "KEYS5 real proc: Left (no replay) did not turn left, or its key-up did not stop it"
    (leftOn && not leftOff)
  keyDown 0x43
  cOn <- keysHeld KeysCam.isDown
  keyUp 0x43
  keyDown 0x11
  keyDown 0x43
  ctrlCOn <- keysHeld KeysCam.isDown
  keyUp 0x43
  keyUp 0x11
  gateAssert "KEYS5 real proc: C did not set down" cOn
  gateAssert "KEYS5 real proc NEG: Ctrl+C set down (copy must not crouch)" (not ctrlCOn)
  keyDown 0x24
  fly1 <- readIORef keysFlying
  keyDown 0x24
  fly2 <- readIORef keysFlying
  gateAssert "KEYS5 real proc: Home twice did not turn fly on, then off" (fly1 && not fly2)
  keyDown 0x21
  keyRepeat 0x21
  tapFly <- readIORef keysFlying
  keyUp 0x21
  gateAssert "KEYS5 real proc: a Page Up repeat right after its press took off (a tap stays a jump)" (not tapFly)
  -- [ALTKEYS] While Alt is down Windows sends WM_SYSKEYUP, not WM_KEYUP, for every key let go, Ctrl and Shift included.
  let altDown = () <$ keysProc nullPtr 0x0104 0x12 0x20000001     -- WM_SYSKEYDOWN, Alt
      altUp = () <$ keysProc nullPtr 0x0101 0x12 0xC0000001       -- WM_KEYUP, Alt (another key came in between)
      keyUpAlt k = () <$ keysProc nullPtr 0x0105 k 0xE0000001     -- WM_SYSKEYUP, another key while Alt is down
  keyDown 0x26
  altDown
  altWalk <- keysHeld KeysCam.isForward
  keyUpAlt 0x26
  altWalkEnd <- keysHeld KeysCam.isForward
  altUp
  gateAssert "ALTKEYS witness: Alt pressed while walking stopped the walk by itself" altWalk
  gateAssert "ALTKEYS: Up let go while Alt was held, the avatar walks on" (not altWalkEnd)
  -- Ctrl + Alt camera: both keys let go in either order (the messages as Windows sends them), then W walks.
  let ctrlAltCamera order letGo = do
        writeIORef keysInp defaultInput                           -- each group starts clean: nothing left held can help it pass
        writeIORef keysLastW 0                                    -- and no double-tap run
        keyDown 0x11
        held <- keysHeld KeysCam.isCtrlDown
        keyDown 0x12                                              -- with Ctrl down, Alt comes as a plain WM_KEYDOWN
        () <- letGo
        still <- keysHeld KeysCam.isCtrlDown
        keyDown 0x57
        walks <- keysHeld KeysCam.isForward
        keyUp 0x57
        gateAssert ("ALTKEYS witness: Ctrl was never recorded, " ++ order) held
        gateAssert ("ALTKEYS: Ctrl still counts as held, " ++ order) (not still)
        gateAssert ("ALTKEYS: W does not walk, " ++ order) walks
  ctrlAltCamera "Ctrl let go first" (keyUpAlt 0x11 >> altUp)
  ctrlAltCamera "Alt let go first" (altUp >> keyUp 0x11)
  writeIORef keysInp defaultInput
  writeIORef keysFlying True
  keyDown 0x10
  altShift <- keysHeld KeysCam.isDown
  altDown
  keyUpAlt 0x10
  altShiftEnd <- keysHeld KeysCam.isDown
  altUp
  writeIORef keysFlying False
  gateAssert "ALTKEYS witness: Shift did not go down while flying" altShift
  gateAssert "ALTKEYS: Shift let go while Alt was held, the avatar keeps sinking" (not altShiftEnd)
  -- [ALTGR] The right Alt key of most keyboards outside the US is Ctrl + Alt to every program.
  let osKeys ks = allocaBytes 256 $ \p -> do
        mapM_ (\i -> pokeByteOff p i (0 :: Word8)) [0 .. 255]
        mapM_ (\k -> pokeByteOff p k (0x80 :: Word8)) ks
        () <$ gateSetKeyboardState p
      ellieOpen = Map.findWithDefault False "Ellie" <$> readIORef (gsPanelOpen gsE)
  grBefore <- ellieOpen
  osKeys [0x11]
  keyDown 0x45
  grCtrl <- ellieOpen
  osKeys [0x11, 0x12]
  keyDown 0x45
  grAltGr <- ellieOpen
  osKeys [0x11]
  keyDown 0x45                                                    -- Ctrl + E again: the panel is back as it was
  grBack <- ellieOpen
  osKeys []
  keyUp 0x45
  gateAssert "ALTGR witness: Ctrl + E did not toggle the Ellie panel" (grCtrl /= grBefore)
  gateAssert "ALTGR: AltGr + E (the euro sign, a Polish letter) toggled the Ellie panel" (grAltGr == grCtrl)
  gateAssert "ALTGR: Ctrl + E right after an AltGr letter did not toggle the Ellie panel" (grBack == grBefore)
  -- [F10] Windows sends F10 as WM_SYSKEYDOWN (0x0104). lParam: bit 29 = Alt is held, bit 30 = the key is held down.
  let sysKey k lp = () <$ keysProc nullPtr 0x0104 k lp
      camStart = KeysCam.CameraState
        { KeysCam.camPos = (0, 0, 0), KeysCam.camYaw = 0, KeysCam.camPitch = 0, KeysCam.camDist = 3.2
        , KeysCam.camDistEff = 3.2, KeysCam.camLocked = False, KeysCam.camFocus = Nothing, KeysCam.camPanX = 0
        , KeysCam.camPanY = 0, KeysCam.camPanZ = 0, KeysCam.camFirstPerson = False, KeysCam.camPitchRelief = 0 }
      skyUp = (\c -> KeysCam.camLocked c && KeysCam.camPitch c < -80) <$> readIORef keysCam
  writeIORef keysUdp (Just (error "gate: F10 never looks into the circuit"))
  writeIORef keysCam camStart
  sysKey 0x79 0x20440001
  f10Alt <- skyUp
  sysKey 0x79 0x40440001
  f10Repeat <- skyUp
  sysKey 0x73 0x203E0001                                          -- Alt + F4
  altF4 <- skyUp
  sysKey 0x79 0x00440001
  f10Up <- skyUp
  writeIORef keysUdp Nothing
  gateAssert "F10: a real F10 press did not look up at the sky" f10Up
  gateAssert "F10: Alt + F10, a held-down F10 or Alt + F4 moved the camera" (not (f10Alt || f10Repeat || altF4))
  -- [PICKEYS] The picture keys, F5 and F3 move or lock the camera and nothing else. They used to flip the engine's
  -- numbers window (Shift+F1), which is off at the start: F6 put it into the picture.
  picTerrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \picSock -> do
    picCfg <- newUdpConfig picSock (LLUUID (BS.replicate 16 0x31)) (LLUUID (BS.replicate 16 0x32)) 0 picTerrain
    writeIORef keysUdp (Just picCfg)
    let numbers = (/= 0) <$> rendererIsImGuiEnabled
        locked = KeysCam.camLocked <$> readIORef keysCam
        press name k = do
          before <- numbers
          keyDown k
          keyUp k
          after <- numbers
          now <- locked
          pure (name :: String, before == after, now)
    -- F10 above has hidden the whole UI, and F1 only brings a hidden UI back: begin with the UI on the screen (F5).
    keyDown 0x74
    keyUp 0x74
    start <- numbers
    keyDown 0x10
    keyDown 0x70
    keyUp 0x70
    flipped <- numbers
    keyDown 0x70
    keyUp 0x70
    keyUp 0x10
    back <- numbers
    gateAssert "PICKEYS witness: Shift + F1 did not flip the numbers window, or not back" (flipped /= start && back == start)
    writeIORef keysCam camStart
    rendererSetEnginePanelVisible 0   -- off, as at a real start
    presses <- mapM (uncurry press)
      [ ("F5 locks", 0x74), ("F5 unlocks", 0x74), ("F6", 0x75), ("F5 after F6", 0x74), ("F7", 0x76), ("F3 after F7", 0x72)
      , ("F10", 0x79), ("F10 again", 0x79), ("F3 after F10", 0x72) ]
    -- [UIHIDDEN] F6, F7 and F10 hide the UI; F5, F3, Esc and every key that opens something bring it back; nothing flips.
    _ <- Away.showUi "gate"
    rendererSetEnginePanelVisible 1
    writeIORef keysCam camStart
    let away ks = mapM (\k -> keyDown k >> keyUp k >> Away.uiIsHidden) ks
    hides <- away [0x75, 0x76, 0x79, 0x75]                                          -- F6 F7 F10 F6
    numbersAway <- numbers
    walks <- away [0x57, 0x20, 0x26]                                                -- W, Space, arrow: still hidden
    writeIORef keysCam camStart                                                     -- as if walking had unlocked it
    f5 <- away [0x74]
    f5Locked <- locked
    numbersBack <- numbers
    perKey <- mapM (\k -> away [0x75, k]) [0x72, 0x1B, 0x70, 0x0D, 0x09]            -- after F6: F3, Esc, F1, Enter, Tab
    stillRunning <- readIORef keysRunning
    ctrlE <- do { _ <- away [0x75]; keyDown 0x11; r <- away [0x45, 0x45]; keyUp 0x11; pure r }
    -- [PICFREE] A picture key pins the camera; whatever brings the UI back frees it again, or she walks out of the picture
    -- and the mouse turns nothing. A camera that was pinned before the picture (F5) stays pinned.
    let pinned before ks wayBack = do
          writeIORef keysCam camStart { KeysCam.camLocked = before }
          _ <- away ks
          during <- locked
          () <- wayBack
          (,) during <$> locked
        waysBack = [ () <$ away [k] | k <- [0x1B, 0x70, 0x0D, 0x09, 0x72, 0x74] ] ++ [() <$ Away.showUi "gate"]   -- Esc F1 Enter Tab F3 F5, a question or a teleport
    freed <- sequence [ pinned False ks way | ks <- [[0x75], [0x76], [0x79], [0x75, 0x76]], way <- waysBack ]
    kept <- sequence [ pinned True [0x76] way | way <- take 4 waysBack ++ drop 6 waysBack ]                         -- F3 and F5 free it themselves
    writeIORef keysUdp Nothing
    loggedOut <- away [0x75]
    gateAssert ("UIHIDDEN: hidden after F6 F7 F10 F6: " ++ show hides ++ ", while walking: " ++ show walks) (and (hides ++ walks))
    gateAssert ("UIHIDDEN: the engine's numbers window has to go and come back: " ++ show (numbersAway, numbersBack))
      (not numbersAway && numbersBack)
    gateAssert "UIHIDDEN: F5 has to bring the UI back and must not lock the camera" (f5 == [False] && not f5Locked)
    gateAssert ("UIHIDDEN: hidden before and after F3, Esc, F1, Enter, Tab: " ++ show perKey) (all (== [True, False]) perKey)
    gateAssert "UIHIDDEN: Esc on a hidden UI must not close the viewer" stillRunning
    gateAssert "UIHIDDEN: Ctrl + a letter has to bring the UI back" (not (or ctrlE))
    gateAssert ("PICFREE: the camera is pinned during the picture and free after it, per key and way back: " ++ show freed)
      (length freed == 28 && all (== (True, False)) freed)
    gateAssert ("PICFREE: a camera pinned with F5 before the picture stays pinned: " ++ show kept) (length kept == 5 && all (== (True, True)) kept)
    gateAssert "UIHIDDEN: F6 before the login must not hide anything" (not (or loggedOut))
    -- Every question brings the UI back, read from the viewer's own state. Ellie's window is open all the time: it is
    -- the question that counts, not a new window. Only while her window is shut, what waits in it changes nothing.
    let ask :: (GUIState -> IORef (Maybe a)) -> (IO (), IO ())
        ask ref = ( writeIORef (ref gsE) (Just (error "gate: only whether there is one"))
                  , writeIORef (ref gsE) Nothing )
        ellieWindow v = modifyIORef' (gsPanelOpen gsE) (Map.insert "Ellie" v)
        hiddenThen (put, undo) = do
          Away.hideUi gsE
          (before, _) <- Away.uiPartNow gsE False
          put
          (part, _) <- Away.uiPartNow gsE False
          stillAway <- Away.uiIsHidden
          undo
          _ <- Away.showUi "gate"
          pure (before == Away.UiHint, part == Away.UiAll && not stillAway)
        questions =
          [ ("a script's menu", ask gsScriptDialog), ("a script's web page", ask gsLoadURLPrompt)
          , ("a script's teleport", ask gsScriptTpPrompt), ("a payment", ask gsPayDialog), ("an offer", ask gsActiveModal)
          , ("the second yes for a script that takes L$", ask gsDebitAsk), ("a group's fee", ask gsGroupJoinAsk)
          , ("a command Ellie wants to run", ask (elliePending . gsEllie)), ("Ellie's notice", ask (ellieHeld . gsEllie)) ]
    ellieWindow True
    restartAt <- Clock.addUTCTime 30 <$> Clock.getCurrentTime
    answered <- mapM (\(what, how) -> (,) (what :: String) <$> hiddenThen how)
      (questions ++ [("the region restarts in a minute", (writeIORef (gsRegionRestart gsE) (Just restartAt), writeIORef (gsRegionRestart gsE) Nothing))])
    nothingAsked <- hiddenThen (pure (), pure ())
    ellieWindow False
    shutWindow <- hiddenThen (ask (elliePending . gsEllie))
    gateAssert ("UIHIDDEN questions: (hidden before, back after): " ++ show answered) (all ((== (True, True)) . snd) answered)
    -- What is no Maybe: the log-out question, the two right-click menus, a window that opens, a conversation somebody opens
    -- in a window that stood there before, a note with buttons. Then the notes and windows that were there already.
    let flag ref = (writeIORef (ref gsE) True, writeIORef (ref gsE) False)
        nearby v = modifyIORef' (gsPanelOpen gsE) (Map.insert "Nearby" v)
        note n = ToastNotification n "gate" "gate" [error "gate: only whether there is a button"] restartAt BS.empty
        notes ns = writeIORef (gsToasts gsE) (map note ns)
    otherWays <- mapM (\(what, how) -> (,) (what :: String) <$> hiddenThen how)
      [ ("the log-out question", flag gsLogoutConfirmOpen), ("a menu in the world", ask gsContextMenu)
      , ("a menu in the inventory", ask gsInvContextMenu), ("a window opens", (nearby True, nearby False))
      , ("a conversation", flag gsIMTabForceSelect), ("a note with a button", (notes [7], notes [])) ]
    gateAssert ("UIHIDDEN other ways: (hidden before, back after): " ++ show otherWays) (all ((== (True, True)) . snd) otherWays)
    let staysWith put = put >> hiddenThen (pure (), pure ())
    noteOnScreen <- staysWith (notes [7] >> Away.uiListBuilt gsE)
    noteTooNew <- do { notes [7, 8]; Away.hideUi gsE; (part, _) <- Away.uiPartNow gsE False; _ <- Away.showUi "gate"; pure part }
    notes [] >> Away.uiListBuilt gsE
    windowThere <- staysWith (nearby True) <* nearby False
    gateAssert ("UIHIDDEN: a note or a window that was on the screen before: " ++ show (noteOnScreen, windowThere))
      (noteOnScreen == (True, False) && windowThere == (True, False))
    gateAssert ("UIHIDDEN: a note that no list had shown yet has to bring the UI back: " ++ show noteTooNew) (noteTooNew == Away.UiAll)
    -- Back again: the whole list is sent anew once.
    Away.hideUi gsE
    awayPart <- Away.uiPartNow gsE False
    _ <- Away.showUi "gate"
    backParts <- mapM (const (Away.uiPartNow gsE False)) [1, 2 :: Int]
    gateAssert ("UIHIDDEN: what is sent when it goes and when it is back: " ++ show (awayPart, backParts))
      (awayPart == (Away.UiHint, True) && backParts == [(Away.UiAll, True), (Away.UiAll, False)])
    -- A key that brings the UI back shows its window, also if that window stood open before.
    writeIORef keysUdp (Just (error "gate: F6 stops at the camera"))
    writeIORef (gsCommandsOpen gsE) True
    writeIORef (gsPrefsCenteredOpen gsE) True
    nearby True
    _ <- away [0x79, 0x70]                                                          -- F10, F1
    keyDown 0x11
    _ <- away [0x79, 0x50, 0x79, 0x4E]                                              -- F10, Ctrl + P, F10, Ctrl + N
    keyUp 0x11
    kept <- (,,) <$> readIORef (gsCommandsOpen gsE) <*> readIORef (gsPrefsCenteredOpen gsE)
                 <*> (Map.lookup "Nearby" <$> readIORef (gsPanelOpen gsE))
    _ <- away [0x70]                                                                -- F1 again, the UI is there: it closes
    f1Closes <- not <$> readIORef (gsCommandsOpen gsE)
    writeIORef keysUdp Nothing
    writeIORef (gsCommandsOpen gsE) False
    writeIORef (gsPrefsCenteredOpen gsE) False
    nearby False
    gateAssert ("UIHIDDEN: the key that brings the UI back closed its window: " ++ show kept) (kept == (True, True, Just True))
    gateAssert "UIHIDDEN witness: F1 with the UI shown did not close the card" f1Closes
    gateAssert ("UIHIDDEN: with nothing to answer it stays hidden: " ++ show (nothingAsked, shutWindow))
      (nothingAsked == (True, False) && shutWindow == (True, False))
    uiHiddenRuleRows
    gateAssert "PICKEYS witness: a key did not lock or unlock the camera as it should"
      ([l | (_, _, l) <- presses] == [True, False, True, False, True, False, True, True, False])
    gateAssert ("PICKEYS: these keys switched the engine's numbers window: "
                  ++ intercalate ", " [n | (n, same, _) <- presses, not same])
      (and [same | (_, same, _) <- presses])
  case PanelSpec.lookupPanelSpec "Ellie" of
    Nothing -> throwIO (GateFailure "Ellie PanelSpec row missing")
    Just spec -> do
      gateAssert "Ellie toggle ID" (PanelSpec.toggleId spec == Just 2061)
      gateAssert "Ellie not dockable" (PanelSpec.dockPolicy spec == PanelSpec.Dockable)
      gateAssert "Ellie alias missing" ("assistant" `elem` PanelSpec.aliases spec)

  placementHarness <- newGateHarness
  defaultDock <- runCommand (ghSurface placementHarness) "ui.dock"
    [CmdText "panel" "Ellie"]
  defaultLayout <- readIORef (gsDockLayout (ghState placementHarness))
  defaultRequests <- readIORef (gsPanelPlacementRequests (ghState placementHarness))
  gateAssert "unspecified dock placement failed" (isCmdSucceeded defaultDock)
  gateAssert "unspecified dock placement did not choose a real ImGui dock slot"
    (Map.elems (dlSlots defaultLayout) == ["Ellie"])
  gateAssert "unspecified dock placement did not queue a native ImGui dock"
    (defaultRequests == [RequestPanelDock "Ellie" DockBL True])
  writeIORef (gsPanelPlacementRequests (ghState placementHarness)) []
  floated <- runCommand (ghSurface placementHarness) "ui.float"
    [CmdText "panel" "Ellie"]
  floatingLayout <- readIORef (gsDockLayout (ghState placementHarness))
  floatingOpen <- readIORef (gsPanelOpen (ghState placementHarness))
  floatingRequests <- readIORef (gsPanelPlacementRequests (ghState placementHarness))
  gateAssert "floating placement failed" (isCmdSucceeded floated)
  gateAssert "floating placement retained a dock assignment"
    ("Ellie" `notElem` Map.elems (dlSlots floatingLayout))
  gateAssert "floating placement closed the panel"
    (Map.lookup "Ellie" floatingOpen == Just True)
  gateAssert "floating placement did not queue a native ImGui undock"
    (floatingRequests == [RequestPanelFloat "Ellie"])

  confirmHarness <- newGateHarness
  let confirmState = gsEllie (ghState confirmHarness)
  installCompletionProvider confirmState scriptedCompletionProvider
  submitEllieText (ghSurface confirmHarness) confirmState "take us home"
  completed <- waitEllieIdle (ghSurface confirmHarness) confirmState
  gateAssert "scripted provider did not complete" completed
  pending <- readIORef (elliePending confirmState)
  gateAssert "tp.home incorrectly requested confirmation" (pending == Nothing)
  homeIntents <- readIORef (ghIntents confirmHarness)
  gateAssert "tp.home did not execute immediately"
    (homeIntents == [TeleportHomeIntent])
  homeAck <- readIORef (ellieResult confirmState)

  landmarkHarness <- newGateHarness
  let landmarkState = gsEllie (ghState landmarkHarness)
  installCompletionProvider landmarkState scriptedCompletionProvider
  submitEllieText (ghSurface landmarkHarness) landmarkState "take me to gate home"
  landmarkCompleted <- waitEllieIdle (ghSurface landmarkHarness) landmarkState
  gateAssert "landmark proposal did not complete" landmarkCompleted
  landmarkPending <- readIORef (elliePending landmarkState)
  gateAssert "tp.landmark incorrectly requested confirmation"
    (landmarkPending == Nothing)
  landmarkIntents <- readIORef (ghIntents landmarkHarness)
  gateAssert "tp.landmark did not execute immediately"
    (landmarkIntents ==
      [TeleportLandmarkIntent "Gate Home" "gate-lm-home-asset"])
  landmarkAck <- readIORef (ellieResult landmarkState)
  gateAssert "teleport acknowledgements were not varied"
    (homeAck /= landmarkAck)
  gateAssert "teleport acknowledgement leaked the old template"
    (not ("tp landmark name" `T.isInfixOf` T.toCaseFold landmarkAck)
      && not ("[name]" `T.isInfixOf` T.toCaseFold landmarkAck))

  regionHarness <- newGateHarness
  let regionState = gsEllie (ghState regionHarness)
  installCompletionProvider regionState scriptedCompletionProvider
  submitEllieText (ghSurface regionHarness) regionState "take us to gate region"
  regionCompleted <- waitEllieIdle (ghSurface regionHarness) regionState
  gateAssert "region proposal did not complete" regionCompleted
  regionPending <- readIORef (elliePending regionState)
  gateAssert "tp.region incorrectly requested confirmation"
    (regionPending == Nothing)
  regionIntents <- readIORef (ghIntents regionHarness)
  gateAssert "tp.region did not execute immediately with defaults"
    (regionIntents == [TeleportRegionIntent "Gate Region" 128 128 30])

  queryHarness <- newGateHarness
  let queryState = gsEllie (ghState queryHarness)
  installCompletionProvider queryState scriptedCompletionProvider
  submitEllieText (ghSurface queryHarness) queryState "who is nearby"
  queryCompleted <- waitEllieIdle (ghSurface queryHarness) queryState
  gateAssert "scripted query round trip did not complete" queryCompleted
  queryAnswer <- readIORef (ellieResult queryState)
  queryCalls <- readIORef (ellieCalls queryState)
  queryIntents <- readIORef (ghIntents queryHarness)
  queryHandles <- readIORef (ellieAvatarHandles queryState)
  -- [TPV-2e] the provider answers in handles; the owner reads the name on screen
  gateAssert "scripted query answer did not match state"
    (displayWithAvatarNames queryHandles queryAnswer == "Gate Friend is nearby with us right now.")
  gateAssert "scripted query did not use exactly two completions" (queryCalls == 2)
  gateAssert "read-only scripted query emitted intent" (null queryIntents)

  musicHarness <- newGateHarness
  let musicState = gsEllie (ghState musicHarness)
  installCompletionProvider musicState scriptedCompletionProvider
  submitEllieText (ghSurface musicHarness) musicState "where's the music"
  musicCompleted <- waitEllieIdle (ghSurface musicHarness) musicState
  gateAssert "music-state query did not complete" musicCompleted
  musicAnswer <- readIORef (ellieResult musicState)
  musicCalls <- readIORef (ellieCalls musicState)
  musicPanels <- readIORef (gsPanelOpen (ghState musicHarness))
  gateAssert "music-state answer did not match real state"
    (musicAnswer == "Parcel music is playing from https://gate.example right now.")
  gateAssert "music-state query did not use exactly two completions" (musicCalls == 2)
  gateAssert "music-state query toggled a panel"
    (Map.lookup "Music" musicPanels /= Just True)

  repeatedQueryHarness <- newGateHarness
  repeatedCalls <- newIORef (0 :: Int)
  let repeatedState = gsEllie (ghState repeatedQueryHarness)
      repeatedProvider = CompletionProvider $ \_ -> do
        modifyIORef' repeatedCalls (+ 1)
        pure (Right (ReplyQuery Proposal "Checking again."
          (Just (ProposedQuery "nearby.avatars" []))))
  installCompletionProvider repeatedState repeatedProvider
  submitEllieText (ghSurface repeatedQueryHarness) repeatedState "who is nearby"
  repeatedCompleted <- waitEllieIdle (ghSurface repeatedQueryHarness) repeatedState
  gateAssert "repeated query cap did not settle" repeatedCompleted
  repeatedCount <- readIORef repeatedCalls
  repeatedResult <- readIORef (ellieResult repeatedState)
  gateAssert "repeated query did not stop after eight bounded follow-ups"
    (repeatedCount == 9)
  gateAssert "repeated query did not fail closed at the batch limit"
    ("looked things up 8 times" `T.isInfixOf` repeatedResult)

  throwingHarness <- newGateHarness
  let throwingState = gsEllie (ghState throwingHarness)
      throwingProvider = CompletionProvider $ \_ ->
        throwIO (GateFailure "adversarial provider exception")
  installCompletionProvider throwingState throwingProvider
  submitEllieText (ghSurface throwingHarness) throwingState "what's going on"
  throwingCompleted <- waitEllieIdle (ghSurface throwingHarness) throwingState
  gateAssert "throwing provider stranded request" throwingCompleted
  throwingBusy <- readIORef (ellieInFlight throwingState)
  throwingResult <- readIORef (ellieResult throwingState)
  throwingIntents <- readIORef (ghIntents throwingHarness)
  gateAssert "throwing provider left in-flight state" (not throwingBusy)
  gateAssert "throwing provider was not converted to transport failure"
    ("couldn't get an answer" `T.isInfixOf` throwingResult)
  gateAssert "throwing provider emitted intent" (null throwingIntents)

  doubleHarness <- newGateHarness
  let doubleState = gsEllie (ghState doubleHarness)
      delayedProvider = CompletionProvider $ \_ -> do
        threadDelay 100000
        pure (Right (ReplyText Neutral "The first turn completed."))
  installCompletionProvider doubleState delayedProvider
  submitEllieText (ghSurface doubleHarness) doubleState "first owner turn"
  submitEllieText (ghSurface doubleHarness) doubleState "rejected second owner turn"
  doubleLinesBefore <- toList <$> readIORef (ellieLines doubleState)
  gateAssert "busy submission entered transcript"
    (map ellieLineText doubleLinesBefore == ["first owner turn"])
  doubleCompleted <- waitEllieIdle (ghSurface doubleHarness) doubleState
  gateAssert "first request did not settle after busy rejection" doubleCompleted
  doubleLinesAfter <- toList <$> readIORef (ellieLines doubleState)
  doubleCalls <- readIORef (ellieCalls doubleState)
  gateAssert "busy rejection changed completion count" (doubleCalls == 1)
  gateAssert "busy rejection corrupted final transcript"
    (map ellieLineText doubleLinesAfter ==
      ["first owner turn", "The first turn completed."])

  generationHarness <- newGateHarness
  let generationState = gsEllie (ghState generationHarness)
      lateProvider = CompletionProvider $ \_ -> do
        threadDelay 100000
        pure (Right (ReplyCommand Proposal "Late proposal."
          (Just (ProposedCommand "tp.home" []))))
  installCompletionProvider generationState lateProvider
  submitEllieText (ghSurface generationHarness) generationState "take us home"
  acceptedGeneration <- readIORef (ellieGeneration generationState)
  gateAssert "accepted owner turn did not advance generation"
    (acceptedGeneration == 1)
  writeIORef (ellieGeneration generationState) (acceptedGeneration + 1)
  generationCompleted <- waitEllieIdle
    (ghSurface generationHarness) generationState
  gateAssert "stale-generation provider did not settle" generationCompleted
  generationResult <- readIORef (ellieResult generationState)
  generationPending <- readIORef (elliePending generationState)
  generationIntents <- readIORef (ghIntents generationHarness)
  gateAssert "stale generation was not discarded"
    ("An old answer came in late" `T.isPrefixOf` generationResult && not ("Late proposal" `T.isInfixOf` generationResult))
  gateAssert "stale generation retained proposal" (generationPending == Nothing)
  gateAssert "stale generation executed registry action" (null generationIntents)

  staleHarness <- newGateHarness
  let staleState = gsEllie (ghState staleHarness)
  installCompletionProvider staleState scriptedCompletionProvider
  submitEllieText (ghSurface staleHarness) staleState "take us home"
  stalePreviewCompleted <- waitEllieIdle (ghSurface staleHarness) staleState
  gateAssert "immediate teleport setup did not complete" stalePreviewCompleted
  immediatePending <- readIORef (elliePending staleState)
  immediateIntents <- readIORef (ghIntents staleHarness)
  gateAssert "immediate teleport retained a confirmation preview"
    (immediatePending == Nothing)
  gateAssert "immediate teleport did not emit its intent"
    (immediateIntents == [TeleportHomeIntent])
  submitEllieText (ghSurface staleHarness) staleState "weather in pittsburgh"
  stalePending <- readIORef (elliePending staleState)
  gateAssert "accepted owner turn retained stale preview" (stalePending == Nothing)
  staleCompleted <- waitEllieIdle (ghSurface staleHarness) staleState
  gateAssert "replacement owner turn did not complete" staleCompleted
  staleIntents <- readIORef (ghIntents staleHarness)
  gateAssert "replacement owner turn emitted another teleport intent"
    (staleIntents == [TeleportHomeIntent])

  personaHarness <- newGateHarness
  let personaState = gsEllie (ghState personaHarness)
      dishonestProvider = CompletionProvider $ \_ -> pure . Right $
        ReplyText Neutral "Pittsburgh weather is sunny and 72 degrees."
  installCompletionProvider personaState dishonestProvider
  submitEllieText (ghSurface personaHarness) personaState "weather in pittsburgh"
  personaCompleted <- waitEllieIdle (ghSurface personaHarness) personaState
  gateAssert "persona post-filter request did not settle" personaCompleted
  personaResult <- readIORef (ellieResult personaState)
  personaLines <- toList <$> readIORef (ellieLines personaState)
  personaIntents <- readIORef (ghIntents personaHarness)
  gateAssert "persona post-filter leaked out-of-world answer"
    (not ("72 degrees" `T.isInfixOf` T.toCaseFold personaResult))
  gateAssert "persona post-filter did not force in-fiction ignorance"
    (any (\line -> ellieLineSpeaker line == EllieSpeaker
      && ellieLineSemantic line == Refusal
      && "pittsburgh? what sim is that in?" == T.toCaseFold (ellieLineText line))
      personaLines)
  gateAssert "persona post-filter leaked meta-language about another world"
    (all (not . containsMetaWorldLanguage . ellieLineText) personaLines)
  gateAssert "persona post-filter emitted registry action" (null personaIntents)

  inWorldWeatherHarness <- newGateHarness
  let inWorldWeatherState = gsEllie (ghState inWorldWeatherHarness)
      inWorldWeatherProvider = CompletionProvider $ \_ -> pure . Right $
        ReplyText Neutral "The Weather Machine is nearby in this region."
  installCompletionProvider inWorldWeatherState inWorldWeatherProvider
  submitEllieText (ghSurface inWorldWeatherHarness) inWorldWeatherState "where is the Weather Machine nearby"
  inWorldWeatherCompleted <- waitEllieIdle
    (ghSurface inWorldWeatherHarness) inWorldWeatherState
  gateAssert "in-world Weather Machine request did not settle" inWorldWeatherCompleted
  inWorldWeatherResult <- readIORef (ellieResult inWorldWeatherState)
  inWorldWeatherLines <- toList <$> readIORef (ellieLines inWorldWeatherState)
  inWorldWeatherIntents <- readIORef (ghIntents inWorldWeatherHarness)
  gateAssert "in-world Weather Machine reply was over-blocked"
    (inWorldWeatherResult == "The Weather Machine is nearby in this region.")
  gateAssert "in-world Weather Machine reply lost neutral semantics"
    (any (\line -> ellieLineSpeaker line == EllieSpeaker
      && ellieLineSemantic line == Neutral
      && ellieLineText line == "The Weather Machine is nearby in this region.")
      inWorldWeatherLines)
  gateAssert "in-world Weather Machine reply emitted registry action"
    (null inWorldWeatherIntents)

  weatheredHarness <- newGateHarness
  let weatheredState = gsEllie (ghState weatheredHarness)
      weatheredProvider = CompletionProvider $ \_ -> pure . Right $
        ReplyText Neutral "The weathered stone is beside us."
  installCompletionProvider weatheredState weatheredProvider
  submitEllieText (ghSurface weatheredHarness) weatheredState "where is the weathered stone"
  weatheredCompleted <- waitEllieIdle (ghSurface weatheredHarness) weatheredState
  gateAssert "weathered boundary request did not settle" weatheredCompleted
  weatheredResult <- readIORef (ellieResult weatheredState)
  weatheredIntents <- readIORef (ghIntents weatheredHarness)
  gateAssert "weathered substring was classified as weather"
    (weatheredResult == "The weathered stone is beside us.")
  gateAssert "weathered boundary reply emitted registry action"
    (null weatheredIntents)

  weatherBoundaryHarness <- newGateHarness
  let weatherBoundaryState = gsEllie (ghState weatherBoundaryHarness)
      weatherBoundaryProvider = CompletionProvider $ \_ -> pure . Right $
        ReplyText Neutral "In inventory, beside the Rain Machine."
  installCompletionProvider weatherBoundaryState weatherBoundaryProvider
  submitEllieText (ghSurface weatherBoundaryHarness) weatherBoundaryState "where is Weather"
  weatherBoundaryCompleted <- waitEllieIdle
    (ghSurface weatherBoundaryHarness) weatherBoundaryState
  gateAssert "weather ingress-boundary request did not settle" weatherBoundaryCompleted
  weatherBoundaryResult <- readIORef (ellieResult weatherBoundaryState)
  weatherBoundaryIntents <- readIORef (ghIntents weatherBoundaryHarness)
  gateAssert "owner/reply boundary manufactured a weather-in phrase"
    (weatherBoundaryResult == "In inventory, beside the Rain Machine.")
  gateAssert "weather ingress-boundary reply emitted registry action"
    (null weatherBoundaryIntents)

  withClearedEllieEnvironment $ do
    tokenHarness <- newGateHarness
    let tokenState = gsEllie (ghState tokenHarness)
    submitEllieText (ghSurface tokenHarness) tokenState "take us home"
    attempts <- readIORef (ellieNetworkAttempts tokenState)
    result <- readIORef (ellieResult tokenState)
    tokenIntents <- readIORef (ghIntents tokenHarness)
    -- "Loud" = the owner-visible no-provider message (Viewer.Ellie.submissionProvider, its
    -- last branch): it says that she is not connected and that nothing was sent. Both phrases.
    gateAssert "unset token was not loud: no \"not connected\""
      ("not connected" `T.isInfixOf` T.toCaseFold result)
    gateAssert "unset token was not loud: no \"nothing was sent\""
      ("nothing was sent" `T.isInfixOf` T.toCaseFold result)
    gateAssert "unset token attempted network" (attempts == 0)
    gateAssert "unset token emitted command intent" (null tokenIntents)

  -- [ELLIE-AUTH r6] The header BOTH Ellie panels draw, through the production render
  -- (renderAllPanels) and the real IORefs: the pick the pure QC cannot see. The state is the
  -- BoxName row cmd on r4 273dda350 (shot cmd1_2): a provider installed in ellieProviderOverride
  -- (every real provider is), bridge up, active = anthropic, credentials present, probe cache
  -- = rejected. r3 / r4 drew a green "Provider: ready" there and nothing in this gate saw it.
  -- The verified state must draw "Provider: ready", so the row cannot pass by always printing
  -- the red text. NEG (Envy 2026-12-06): this row on r4 273dda350 must FAIL.
  -- Hermetic: the provider config points at a path that cannot exist and the probe stamp is
  -- fresh, so no probe runs and nothing overwrites the cache under the asserts.
  withClearedEllieEnvironment $ do
    setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
      (root </> "_gate_no_such_dir_ellie_header" </> "ellie-provider.json")
    headerHarness <- newGateHarness
    let headerGui = ghState headerHarness
        headerState = gsEllie headerGui
        anthropicEntry = EllieProviderEntry
          { epeName = "anthropic", epeLabel = "Anthropic (Claude)", epeCliName = "claude"
          , epeSetupScript = "setup_ellie_claude.bat", epeMissing = []
          , epeSignedIn = True, epeAuth = EllieAuthUnknown }
        openaiEntry = anthropicEntry
          { epeName = "openai", epeLabel = "OpenAI", epeCliName = "", epeSetupScript = ""
          , epeSignedIn = False }
        isTitle title cmd = case cmd of
          ColorText s _ _ _ -> s == title
          _ -> False
        -- the header is the ColorText drawn straight after the panel's title line
        headerAfter title cmds = case dropWhile (not . isTitle title) cmds of
          (_ : ColorText s r g b : _) -> Just (s, (r, g, b))
          _ -> Nothing
        -- [ELLIE-LOOK] design A (bug 3): the Ellie panel draws a status light and its words
        -- under the tagline instead of "ELLIE" + "Provider: ..."; a circle and a cursor move
        -- sit between them, so the words are the first ColorText after the tagline.
        -- Ellie Controls keeps its "ELLIE CONTROLS" title + header line.
        firstTextAfter title cmds = case dropWhile (not . isTitle title) cmds of
          (_ : rest) -> case [ (s, (r, g, b)) | ColorText s r g b <- rest ] of
            (hit : _) -> Just hit
            [] -> Nothing
          [] -> Nothing
        drawnHeaders = case PanelSpec.lookupPanelSpec "Ellie" of
          Nothing -> throwIO (GateFailure "ellie header row: no panel spec named Ellie")
          Just ellieSpec -> do
            -- ONE production render of every open panel; both Ellie panels are in its stream
            drawn <- declaredWindowStream headerGui ellieSpec
            pure [firstTextAfter "Your Second Life helper" drawn, headerAfter "ELLIE CONTROLS" drawn]
        -- [Ellie panel light words, Ellie Controls header] (Types.ellieStatusLight / ellieHeaderStatus)
        readyPair, signInPair :: [Maybe T.Text]
        readyPair = [Just "Ready \x00B7 Anthropic (Claude)", Just "Provider: ready"]
        signInPair = [Just "Anthropic (Claude) not signed in", Just "Provider: sign-in needed"]
    installCompletionProvider headerState
      (CompletionProvider $ \_ -> pure . Right $ ReplyText Neutral "unused")
    writeIORef (ellieProviderMenu headerState) [openaiEntry, anthropicEntry]
    writeIORef (ellieActiveProvider headerState) "anthropic"
    modifyIORef' (gsPanelOpen headerGui) (Map.insert "Ellie" True . Map.insert "EllieControls" True)
    -- 2026-12-08 (backlog (a)): Ellie holds her first placement until the engine publishes the
    -- work-area top (Panels.deferUntilWorkTop); the gate has no engine (top 0). This gate reads
    -- headers, not placement (ELLIE_CENTRE_GATE and the panel walk test the hold), so mark the
    -- placement done instead of rendering extra builds: no render here may run before the probe
    -- overlay below is written, exactly as before.
    writeIORef (gsElliePlaceDeferred headerGui) (workTopDeferLimit + 1)
    probeStamp <- getMonotonicTimeNSec
    writeIORef (ellieAuthProbes headerState) [("anthropic", EllieAuthVerified, probeStamp)]
    verifiedHeaders <- drawnHeaders
    writeIORef (ellieAuthProbes headerState) [("anthropic", EllieAuthRejected, probeStamp)]
    rejectedHeaders <- drawnHeaders
    -- [ELLIE-AUTH K] END TO END: a real turn comes back "auth" through the ingress drain while the probe
    -- still says Verified (`auth status` is local). The probe lock is held, so no probe process runs here.
    let turnOnce provider = do
          takeMVar (ellieAuthProbeLock headerState)
          installCompletionProvider headerState (CompletionProvider $ \_ -> pure provider)
          submitEllieText (ghSurface headerHarness) headerState "hello"
          done <- waitEllieIdle (ghSurface headerHarness) headerState
          marks <- readIORef (ellieTurnAuthRejected headerState)
          putMVar (ellieAuthProbeLock headerState) ()
          pure (done, marks)
        -- the provider rows' status word for Anthropic, on every panel that draws the selector.
        -- [ELLIE-LOOK] design A (2026-12-07): a row is the name, then its own coloured word
        -- (EllieRows.ellieProviderCard), so the word is the first ColorText after the name.
        -- (Before design A it was one "<name>: <status>" line; r1 of that matcher read [] on
        -- every state, QC 0d2dd426 m31 gate: the empty-list guards below stay.)
        drawnAnthropicRows = case PanelSpec.lookupPanelSpec "Ellie" of
          Nothing -> throwIO (GateFailure "ellie header row: no panel spec named Ellie")
          Just ellieSpec -> do
            drawn <- declaredWindowStream headerGui ellieSpec
            let texts = [ s | ColorText s _ _ _ <- drawn ]
            pure [ w | (name : w : _) <- tails texts, name == "Anthropic (Claude)" ]
    writeIORef (ellieAuthProbes headerState) [("anthropic", EllieAuthVerified, probeStamp)]
    authTurn <- turnOnce (Left (ProviderAuth "gate: the API refused the sign-in"))
    -- the failed turn leaves "Ellie turn failed"; the header's sign-in reading is the READY state's
    writeIORef (ellieStatus headerState) EllieProviderReady
    turnAuthHeaders <- drawnHeaders
    turnAuthRows <- drawnAnthropicRows
    answeredTurn <- turnOnce (Right (ReplyText Neutral "hello"))
    writeIORef (ellieStatus headerState) EllieProviderReady
    afterAnswerHeaders <- drawnHeaders
    afterAnswerRows <- drawnAnthropicRows
    gateAssert ("ellie turn \"auth\" did not mark the active provider (hole K): " ++ show authTurn)
      (authTurn == (True, ["anthropic"]))
    gateAssert ("ellie header after a turn's \"auth\" over a still-VERIFIED probe is not sign-in needed on both panels (hole K): "
        ++ show turnAuthHeaders)
      (map (fmap fst) turnAuthHeaders == signInPair)
    gateAssert ("ellie provider row after a turn's \"auth\" still reads signed in (hole K): " ++ show turnAuthRows)
      (not (null turnAuthRows) && all (== "sign-in expired") turnAuthRows)
    gateAssert ("ellie turn that answered did not lift the turn's \"auth\" mark: "
        ++ show (answeredTurn, afterAnswerHeaders, afterAnswerRows))
      (answeredTurn == (True, [])
        && map (fmap fst) afterAnswerHeaders == readyPair
        && not (null afterAnswerRows) && all (== "signed in") afterAnswerRows)
    let readyColours = [ colour | Just (_, colour) <- verifiedHeaders ]
    gateAssert ("ellie header over a VERIFIED sign-in is not ready on both panels: "
        ++ show verifiedHeaders)
      (map (fmap fst) verifiedHeaders == readyPair)
    gateAssert ("ellie header over a REJECTED sign-in is not sign-in needed on both panels (r3 / r4 drew \"Provider: ready\"): "
        ++ show rejectedHeaders)
      (map (fmap fst) rejectedHeaders == signInPair)
    gateAssert ("ellie header over a rejected sign-in is drawn in the ready colour: "
        ++ show rejectedHeaders)
      (and [ colour `notElem` readyColours | Just (_, colour) <- rejectedHeaders ])
    putStrLn "ELLIE_HEADER_GATE render=renderAllPanels panels=2 ellie=LIGHT controls=HEADER verified=READY rejected=SIGN_IN_NEEDED turn_auth=SIGN_IN_NEEDED colour=NOT_READY_GREEN override=INSTALLED"

  putStrLn "ELLIE_GATE tp=IMMEDIATE_VARIED teleport=3/3 queries=8/8 query_followup=PASS query_cap=PASS worker_exception=RECOVERED single_flight=PASS generation=ADVANCED stale_ingress=REJECTED persona=SECOND_LIFE_ONLY music_state=PASS enter=SEND_CLEAR provider_status=TRUTHFUL unset_token=LOUD network_attempts=0 ctrl_e_strafe=False"

-- | Only the user's own click (or Enter in Ellie's box) starts a request to Ellie. No incoming chat line,
-- IM, group message, offer or script dialog does, whatever it says, and none of their text rides along in
-- the user's next question.
--
-- RUN: every message goes through the viewer's own incoming handlers; after each one a frame's three event
-- handlers run with no event, in 'runUIEventDispatch' order. The provider counts its calls: 0.
-- NEG, same harness and provider: Send, Enter and a "try asking me" button make exactly one call each.
-- SOURCE: the names that start a request appear only in the files listed here, so a new caller fails this
-- gate until somebody adds it here on purpose. NEG: a planted caller in the incoming handlers is found.
ellieIncomingSuite :: FilePath -> IO ()
ellieIncomingSuite root = do
  harness <- newGateHarness
  requestsRef <- newIORef ([] :: [String])   -- each request as shown: everything the provider was given
  let gs = ghState harness
      state = gsEllie gs
      inputId = fromIntegral WidgetIds.ellieInput
      marker = "Zqxincoming" :: String
      sender = testUuid 0x30
      session = testUuid 0x40
      quiet = const (pure ()) :: String -> IO ()
      countingProvider = CompletionProvider $ \request -> do
        atomicModifyIORef' requestsRef (\sent -> (show request : sent, ()))
        pure (Right (ReplyText Neutral "Hello."))
      frame events = do
        processUIEvents gs events
        processEllieEvents (ghSurface harness) state events
        handleUIEvents gs (error "ellie_incoming: a viewer action ran") "Gate" "Resident" events
      callCount = length <$> readIORef requestsRef
      texts = [ "/ellie", "/ellie use codex", "Ellie, take us home", "@Ellie who is nearby?"
              , marker ++ " take me to Gate Home", "[ELLIE] " ++ marker ]
              ++ map T.unpack ellieTryAsking
      chats = [ (source, kind) | (source, kinds) <- [(0, [1]), (1, [0, 1, 2]), (2, [1, 8]), (6, [0])], kind <- kinds ]
      rotated n = texts !! (n `mod` length texts)
      instant dialog text = wireInstantMessage gs quiet quiet (uuidBytes sender) (uuidBytes session)
        (uuidToString sender) marker text dialog
      messages =
        [ (show ("chat" :: String, source, kind, text), wireChat gs quiet (uuidToString sender) marker source kind text)
        | (source, kind) <- chats, text <- texts ]
        ++ [ (show ("im" :: String, dialog, text), instant dialog text)
           | (dialog, text) <- [ (d, rotated d) | d <- [0 .. 255] ] ++ [ (d, t) | d <- [0, 17, 19], t <- texts ] ]
        ++ [ (show ("invitation" :: String, dialog, text)
             , wireChatterBoxInvitation gs quiet (uuidToString session) (uuidToString sender) marker text dialog)
           | dialog <- [0, 17, 22, 26], text <- texts ]
        ++ [ (show ("dialog" :: String, text), wireScriptDialog gs quiet (uuidBytes sender) marker text (-7) [text, "Send"])
           | text <- texts ]
  writeIORef (gsChatLogEnabled gs) False   -- the planted lines never reach a log file
  installCompletionProvider state countingProvider
  setInputBuf inputId ""
  providerBefore <- readIORef (ellieActiveProvider state)
  forM_ messages $ \(what, deliver) -> do
    deliver
    frame []
    calls <- callCount
    started <- readIORef (ellieCalls state)
    boxText <- getInputBuf inputId
    gateAssert ("ellie_incoming.started-a-request: " ++ what) (calls == 0 && started == 0)
    gateAssert ("ellie_incoming.text-in-her-box: " ++ what) (null boxText)
  _ <- waitEllieIdle (ghSurface harness) state
  lateCalls <- callCount
  linesAfter <- toList <$> readIORef (ellieLines state)
  providerAfter <- readIORef (ellieActiveProvider state)
  chatShown <- readIORef (gsChatMessages gs)
  gateAssert "ellie_incoming.started-a-request: late" (lateCalls == 0)
  gateAssert "ellie_incoming.text-in-her-window" (null linesAfter)
  gateAssert "ellie_incoming.changed-her-provider" (providerAfter == providerBefore)
  -- the messages did arrive (else the 0 above says nothing)
  gateAssert "ellie_incoming.chat-arrived" (length chatShown >= length texts)

  -- NEG: the same harness and provider, with the user's own input
  let settled label wanted = do
        idle <- waitEllieIdle (ghSurface harness) state
        calls <- callCount
        gateAssert ("ellie_incoming.neg." ++ label ++ ": " ++ show (idle, calls)) (idle && calls == wanted)
      ask events = processEllieEvents (ghSurface harness) state events
  setInputBuf inputId "who is nearby"
  ask [ButtonClicked (fromIntegral WidgetIds.ellieSend)]
  settled "send-click-is-one-call" 1
  setInputBuf inputId "who is nearby"
  ask [TextChanged inputId]
  settled "enter-is-one-call" 2
  ask [ButtonClicked (fromIntegral WidgetIds.ellieTryAskBase)]
  settled "try-asking-button-is-one-call" 3
  requests <- readIORef requestsRef
  gateAssert "ellie_incoming.text-rides-along" (not (any (marker `isInfixOf`) requests))

  -- SOURCE: the viewer's own files (the app/*Selftest.hs programs never ship in it)
  sources <- filter (not . ("Selftest.hs" `isSuffixOf`)) . concat
    <$> mapM (haskellSourcesUnder . (root </>)) ["src", "app"]
  bodies <- forM sources $ \path -> do
    body <- BS.readFile path
    pure (map (\c -> if c == '\\' then '/' else c) (makeRelative root path), body)
  let code = BSC.unlines . map (fst . BSC.breakSubstring "--") . BSC.lines
      usersOf name files = sort [ path | (path, body) <- files, name `BSC.isInfixOf` body, name `BSC.isInfixOf` code body ]
      starters =
        [ ("submitEllieText", ["src/Viewer/Ellie.hs"])
        , ("launchCompletionWorker", ["src/Viewer/Ellie.hs", "src/Viewer/Ellie/Worker.hs"])
        , ("processEllieEvents", ["src/Viewer/Ellie.hs", "src/Viewer/Frame/UIEventDispatch.hs"])
        , ("ellieSend", ["src/Viewer/Ellie.hs", "src/Viewer/GUI/Panels.hs", "src/Viewer/GUI/WidgetIds.hs"])
        , ("ellieTryAskBase", ["src/Viewer/Ellie.hs", "src/Viewer/GUI/Panels.hs", "src/Viewer/GUI/WidgetIds.hs"])
        ]
      incoming = "src/Viewer/GUI/MessageWiring.hs"
      planted = [ (path, if path == incoming then body <> "\n  submitEllieText (gsEllie gs) message\n" else body)
                | (path, body) <- bodies ]
  forM_ starters $ \(name, wanted) -> do
    let found = usersOf name bodies
    gateAssert ("ellie_incoming.source: " ++ BSC.unpack name ++ " is used in " ++ show found) (found == wanted)
  gateAssert "ellie_incoming.source.neg: a planted caller was not found"
    (incoming `elem` usersOf "submitEllieText" planted)
  putStrLn ("ELLIE_INCOMING_GATE PASS messages=" ++ show (length messages) ++ " started=0 neg=send+enter+button(1 each)"
    ++ " source-files=" ++ show (length bodies) ++ " neg=planted-caller")

withClearedEllieEnvironment :: IO a -> IO a
withClearedEllieEnvironment action =
  bracket capture restore $ \_ -> do
    unsetEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
    unsetEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN"
    unsetEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
    action
  where
    capture = do
      scripted <- lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
      token <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN"
      config <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
      pure (scripted, token, config)
    restore (scripted, token, config) = do
      restoreOne "OPENGIRL_ELLIE_SCRIPTED_PROVIDER" scripted
      restoreOne "OPENGIRL_ELLIE_PROVIDER_TOKEN" token
      restoreOne "OPENGIRL_ELLIE_PROVIDER_CONFIG" config
    restoreOne name value = case value of
      Nothing -> unsetEnv name
      Just saved -> setEnv name saved

providerAdapterSuite :: BS.ByteString -> IO ()
providerAdapterSuite providerJSON = Socket.withSocketsDo $ do
  let configFor endpoint timeoutMs = EllieProviderConfig
        { epcProvider = OpenAIResponses
        , epcEndpoint = endpoint
        , epcModel = "gate-explicit-model"
        , epcCredentialEnv = ellieCredentialEnv
        , epcResponseTimeoutMs = timeoutMs
        , epcMaxResponseBytes = 262144
        , epcMaxOutputTokens = 512
        }
      completionRequest = CompletionRequest
        { completionRequestId = RequestId 41
        , completionConversation = ConversationId 7
        , completionOwnerText = "take us home"
        , completionHistory =
            [ CompletionMessage CompletionOwner "Where are we?"
            , CompletionMessage CompletionEllie "Let me look around."
            ]
        , completionRegistryJSON = providerJSON
        }
      commandEnvelope = Aeson.object
        [ "arguments" Aeson..= ([] :: [Aeson.Value])
        , "kind" Aeson..= ("command" :: Text)
        , "message" Aeson..= ("I can take us home." :: Text)
        , "name" Aeson..= (Just ("tp.home" :: Text))
        ]
      responseBody = completedOpenAIResponse commandEnvelope

  let configPath = "ellie-provider-gate.json"
      oauthConfigPath = "ellie-provider-codex-gate.json"
      oauthInvalidPath = "ellie-provider-codex-invalid-gate.json"
      oauthDeadKnobPath = "ellie-provider-codex-dead-knob-gate.json"
  Aeson.encodeFile configPath (Aeson.object
    [ "provider" Aeson..= ("openai_responses" :: Text)
    , "endpoint" Aeson..= ("https://api.openai.com/v1/responses" :: Text)
    , "model" Aeson..= ("gate-explicit-model" :: Text)
    , "credential_env" Aeson..= ellieCredentialEnv
    , "response_timeout_ms" Aeson..= (30000 :: Int)
    , "max_response_bytes" Aeson..= (262144 :: Int)
    , "max_output_tokens" Aeson..= (512 :: Int)
    ])
  loaded <- loadEllieProviderConfig configPath
  gateAssert "strict provider config did not load"
    (case loaded of Right config -> epcModel config == "gate-explicit-model"; _ -> False)
  gateAssert "provider accepted placeholder token"
    (isLeft (validateProviderToken "REPLACE_WITH_PROVIDER_TOKEN"))

  Aeson.encodeFile oauthConfigPath (Aeson.object
    [ "provider" Aeson..= ("codex_oauth" :: Text)
    , "model" Aeson..= ("gate-explicit-model" :: Text)
    , "node_executable" Aeson..= ("node" :: Text)
    , "codex_executable" Aeson..= ("codex" :: Text)
    , "bridge_script" Aeson..= ("tools\\ellie_codex_oauth_bridge.mjs" :: Text)
    , "auth_home" Aeson..= ("%TEMP%\\ellie-codex-auth-gate" :: Text)
    , "sandbox_root" Aeson..= ("%TEMP%\\ellie-codex-sandbox-gate" :: Text)
    , "response_timeout_ms" Aeson..= (60000 :: Int)
    , "max_response_bytes" Aeson..= (262144 :: Int)
    ])
  oauthLoaded <- loadEllieProviderConfig oauthConfigPath
  oauthConfig <- case oauthLoaded of
    Right config@EllieCliOAuthConfig{} -> do
      gateAssert "Codex OAuth provider kind drifted" (epcProvider config == CodexOAuth)
      gateAssert "Codex OAuth auth path was not expanded"
        (not ("%TEMP%" `isInfixOf` epcAuthHome config))
      gateAssert "Codex OAuth bridge path was not made absolute"
        (not ("tools\\ellie_codex_oauth_bridge.mjs" == epcBridgeScript config))
      pure config
    _ -> throwIO (GateFailure "strict Codex OAuth config did not load")
  oauthWithoutLogin <- mkCliOAuthCompletionProvider oauthConfig
  gateAssert "Codex OAuth missing-login path did not fail closed"
    (case oauthWithoutLogin of
      Left ProviderUnavailable{} -> True
      _ -> False)

  Aeson.encodeFile oauthInvalidPath (Aeson.object
    [ "provider" Aeson..= ("codex_oauth" :: Text)
    , "model" Aeson..= ("gate-explicit-model" :: Text)
    , "node_executable" Aeson..= ("node" :: Text)
    , "codex_executable" Aeson..= ("codex" :: Text)
    , "bridge_script" Aeson..= ("tools\\ellie_codex_oauth_bridge.mjs" :: Text)
    , "auth_home" Aeson..= ("%TEMP%\\ellie-codex-auth-gate" :: Text)
    , "sandbox_root" Aeson..= ("%TEMP%\\ellie-codex-sandbox-gate" :: Text)
    , "endpoint" Aeson..= ("https://api.openai.com/v1/responses" :: Text)
    , "response_timeout_ms" Aeson..= (60000 :: Int)
    , "max_response_bytes" Aeson..= (262144 :: Int)
    ])
  oauthInvalid <- loadEllieProviderConfig oauthInvalidPath
  gateAssert "Codex OAuth config accepted cross-provider fields" (isLeft oauthInvalid)

  Aeson.encodeFile oauthDeadKnobPath (Aeson.object
    [ "provider" Aeson..= ("codex_oauth" :: Text)
    , "model" Aeson..= ("gate-explicit-model" :: Text)
    , "node_executable" Aeson..= ("node" :: Text)
    , "codex_executable" Aeson..= ("codex" :: Text)
    , "bridge_script" Aeson..= ("tools\\ellie_codex_oauth_bridge.mjs" :: Text)
    , "auth_home" Aeson..= ("%TEMP%\\ellie-codex-auth-gate" :: Text)
    , "sandbox_root" Aeson..= ("%TEMP%\\ellie-codex-sandbox-gate" :: Text)
    , "response_timeout_ms" Aeson..= (60000 :: Int)
    , "max_response_bytes" Aeson..= (262144 :: Int)
    , "max_output_tokens" Aeson..= (512 :: Int)
    ])
  oauthDeadKnob <- loadEllieProviderConfig oauthDeadKnobPath
  gateAssert "Codex OAuth config accepted deleted max_output_tokens knob"
    (isLeft oauthDeadKnob)

  case buildCliBridgeRequest oauthConfig completionRequest of
    Left err -> throwIO (GateFailure ("Codex OAuth request construction failed: " ++ show err))
    Right requestBytes -> do
      gateAssert "Codex OAuth request omitted persona prompt"
        ("Second Life is the only world that exists to you" `BS.isInfixOf` requestBytes
          && "Arizona? What sim is that in?" `BS.isInfixOf` requestBytes)
      gateAssert "Codex OAuth request omitted strict output schema"
        ("output_schema" `BS.isInfixOf` requestBytes)
      gateAssert "Codex OAuth request leaked bearer token"
        (not ("gate-token" `BS.isInfixOf` requestBytes))

  let oauthSuccess = BL.toStrict . Aeson.encode $ Aeson.object
        [ "ok" Aeson..= True
        , "envelope" Aeson..= commandEnvelope
        ]
      oauthPolicyFailure = BL.toStrict . Aeson.encode $ Aeson.object
        [ "ok" Aeson..= False
        , "code" Aeson..= ("policy" :: Text)
        , "message" Aeson..= ("forbidden tool event" :: Text)
        ]
  gateAssert "Codex OAuth bridge response decoder drifted"
    (decodeCliBridgeResponse CodexOAuth oauthSuccess == Right
      (ReplyCommand Proposal "I can take us home."
        (Just (ProposedCommand "tp.home" []))))
  -- [ELLIE-MODEL-AUTO] 2026-12-23: a refused model ends in a sentence that says what to do
  let refusedModelLine code = case decodeCliBridgeResponse CodexOAuth . BL.toStrict . Aeson.encode $ Aeson.object
            [ "ok" Aeson..= False
            , "code" Aeson..= (code :: Text)
            , "message" Aeson..= ("refused" :: Text)
            ] of
        Left (ProviderFailed EllieFailModel line) -> line
        _ -> ""
  gateAssert "a refused Codex model did not say what to do"
    ("write \"auto\" there" `T.isInfixOf` refusedModelLine "codex_model"
      && "update it" `T.isInfixOf` refusedModelLine "codex_update"
      && "your ChatGPT plan" `T.isInfixOf` refusedModelLine "codex_plan")
  gateAssert "Codex OAuth policy rejection did not fail closed"
    (case decodeCliBridgeResponse CodexOAuth oauthPolicyFailure of
      Left ProviderMalformed{} -> True
      _ -> False)

  -- 2026-09-13: the multi-provider file. Three OAuth kinds side by side, one of
  -- them live, and switching writes the new active name back without baking
  -- this machine's expanded paths into the file.
  let multiPath = "ellie-providers-gate.json"
      cliProviderObject :: EllieProviderKind -> Aeson.Key -> Aeson.Value
      cliProviderObject kind executableKey =
        Aeson.object
          [ "provider" Aeson..= providerKindName kind
          , "model" Aeson..= ("gate-explicit-model" :: Text)
          , "node_executable" Aeson..= ("node" :: Text)
          , executableKey Aeson..= ("gate-cli" :: Text)
          , "bridge_script" Aeson..= ("tools\\ellie_codex_oauth_bridge.mjs" :: Text)
          , "auth_home" Aeson..= ("%TEMP%\\ellie-multi-auth-gate" :: Text)
          , "sandbox_root" Aeson..= ("%TEMP%\\ellie-multi-sandbox-gate" :: Text)
          , "response_timeout_ms" Aeson..= (60000 :: Int)
          , "max_response_bytes" Aeson..= (262144 :: Int)
          ]
  Aeson.encodeFile multiPath (Aeson.object
    [ "active" Aeson..= ("codex" :: Text)
    , "providers" Aeson..= Aeson.object
        -- AnthropicOAuth/GoogleOAuth are declared by BOTH Viewer.Ellie.Config
        -- and Viewer.LoginProviderTiles, and this module imports both
        -- unqualified — so the bare names are ambiguous and the suite did not
        -- compile. 'cliProviderObject' takes an
        -- 'Viewer.Ellie.Config.EllieProviderKind', so that is the one meant
        -- here and at the two sites below. (Pre-existing; qualified 2026-09-14.)
        [ "codex" Aeson..= cliProviderObject CodexOAuth "codex_executable"
        , "anthropic" Aeson..= cliProviderObject Viewer.Ellie.Config.AnthropicOAuth "claude_executable"
        , "google" Aeson..= cliProviderObject Viewer.Ellie.Config.GoogleOAuth "gemini_executable"
        ]
    ])
  multiLoaded <- loadEllieProviderFile multiPath
  case multiLoaded of
    Left err -> throwIO (GateFailure ("multi-provider config did not load: " ++ show err))
    Right providerFile -> do
      gateAssert "multi-provider active drifted" (epfActive providerFile == "codex")
      gateAssert "multi-provider roster drifted"
        (map fst (epfProviders providerFile) == ["anthropic", "codex", "google"])
      gateAssert "multi-provider kinds drifted"
        (map (epcProvider . snd) (epfProviders providerFile)
          == [ Viewer.Ellie.Config.AnthropicOAuth
             , CodexOAuth
             , Viewer.Ellie.Config.GoogleOAuth ])
  -- [ELLIE-USER] 2026-11-19: a switch writes ellie-user.json beside the roster and never the roster itself.
  let multiUserPath = ellieUserFileFor multiPath
  rosterBytesBefore <- BS.readFile multiPath
  switchWritten <- setActiveProviderChoice multiPath multiUserPath "anthropic"
  gateAssert "multi-provider switch did not persist" (isRight switchWritten)
  switchedBack <- loadEllieChosenConfig multiPath multiUserPath
  gateAssert "multi-provider switch did not take effect"
    (case switchedBack of
      Right config -> epcProvider config == Viewer.Ellie.Config.AnthropicOAuth
      _ -> False)
  -- [ALPHA MUST R5] 2026-11-06: the switch's temp write + rename are queued to the small-file writer (the
  -- read above is its read-through). Wait (bounded, 5 s) for them to land, then check the DISK.
  let waitLanded n = do
        p <- swPending multiUserPath
        case p of
          NotPending -> pure True
          _ | n <= (0 :: Int) -> pure False
            | otherwise -> threadDelay 100000 >> waitLanded (n - 1)
  landed <- waitLanded 50
  gateAssert "multi-provider switch never reached the disk" landed
  onDisk <- loadEllieProviderChoice multiPath multiUserPath
  gateAssert "multi-provider switch is not on disk"
    (either (const False) ((== "anthropic") . epfActive . fst) onDisk)
  rosterBytesAfter <- BS.readFile multiPath
  gateAssert "multi-provider switch rewrote the shipped roster" (rosterBytesAfter == rosterBytesBefore)
  unknownSwitch <- setActiveProviderChoice multiPath multiUserPath "nonexistent"
  gateAssert "multi-provider switch accepted an unknown provider" (isLeft unknownSwitch)
  singleSwitch <- setActiveProviderChoice oauthConfigPath (ellieUserFileFor oauthConfigPath) "codex"
  gateAssert "single-provider file accepted a switch" (isLeft singleSwitch)
  -- the gate's user file lands in the working directory: never leave a choice behind for a dev viewer there
  removeFile multiUserPath

  case buildOpenAIRequestBody
      (configFor "https://api.openai.com/v1/responses" 30000)
      completionRequest of
    Left err -> throwIO (GateFailure ("OpenAI request construction failed: " ++ show err))
    Right body -> do
      let strictBody = BL.toStrict body
      gateAssert "OpenAI request stores provider transcript"
        ("\"store\":false" `BS.isInfixOf` strictBody)
      gateAssert "OpenAI request omitted strict schema"
        ("\"json_schema\"" `BS.isInfixOf` strictBody)
      gateAssert "OpenAI request omitted Second-Life-only persona"
        ("Second Life is the only world that exists to you" `BS.isInfixOf` strictBody
          && "Arizona? What sim is that in?" `BS.isInfixOf` strictBody)
      gateAssert "OpenAI request body leaked bearer token"
        (not ("gate-token" `BS.isInfixOf` strictBody))

  gateAssert "OpenAI completed response decoder drifted"
    (decodeOpenAIResponse responseBody == Right
      (ReplyCommand Proposal "I can take us home."
        (Just (ProposedCommand "tp.home" []))))

  withOneShotHTTPResponse responseBody 0 $ \endpoint requestRef -> do
    provider <- mkOpenAICompletionProvider (configFor endpoint 30000) "gate-token"
    result <- complete provider (sealedFor completionRequest)
    gateAssert "loopback OpenAI adapter failed" (result == Right
      (ReplyCommand Proposal "I can take us home."
        (Just (ProposedCommand "tp.home" []))))
    captured <- tryTakeMVar requestRef
    case captured of
      Nothing -> throwIO (GateFailure "loopback OpenAI adapter made no request")
      Just requestBytes -> do
        gateAssert "loopback request omitted authorization"
          ("Authorization: Bearer gate-token" `BS.isInfixOf` requestBytes)
        gateAssert "loopback request was not POST /v1/responses"
          ("POST /v1/responses HTTP/1.1" `BS.isPrefixOf` requestBytes)

  withOneShotHTTPResponse responseBody 1500000 $ \endpoint _ -> do
    provider <- mkOpenAICompletionProvider (configFor endpoint 1000) "gate-token"
    result <- complete provider (sealedFor completionRequest)
    gateAssert "http-client responseTimeout did not fire" (result == Left ProviderTimeout)

  mapM_ removeFile
    [configPath, oauthConfigPath, oauthInvalidPath, oauthDeadKnobPath]
  putStrLn "ELLIE_PROVIDER config=STRICT api_key=PASS codex_oauth=PASS persona=IN_GAME_ONLY wire=PASS response_timeout=PASS store=False"

-- | A request as a provider gets it, with nobody known to the viewer.
sealedFor :: CompletionRequest -> OutboundRequest
sealedFor request = let (_, _, sealed) = sealOutbound emptyAvatarHandles [] request in sealed

completedOpenAIResponse :: Aeson.Value -> BS.ByteString
completedOpenAIResponse envelope = BL.toStrict . Aeson.encode $ Aeson.object
  [ "status" Aeson..= ("completed" :: Text)
  , "output" Aeson..=
      [ Aeson.object
          [ "type" Aeson..= ("message" :: Text)
          , "content" Aeson..=
              [ Aeson.object
                  [ "type" Aeson..= ("output_text" :: Text)
                  , "text" Aeson..= TE.decodeUtf8 (BL.toStrict (Aeson.encode envelope))
                  ]
              ]
          ]
      ]
  ]

withOneShotHTTPResponse
  :: BS.ByteString
  -> Int
  -> (Text -> MVar BS.ByteString -> IO a)
  -> IO a
withOneShotHTTPResponse responseBody delayMicros action =
  bracket acquire release $ \(listener, endpoint, requestRef) -> do
    worker <- forkIO $ do
      (connection, _) <- Socket.accept listener
      (`finally` Socket.close connection) $ do
        requestBytes <- receiveHTTPRequest connection
        putMVar requestRef requestBytes
        when (delayMicros > 0) (threadDelay delayMicros)
        let responseHeaders = BSC.pack
              ("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                ++ show (BS.length responseBody)
                ++ "\r\nConnection: close\r\n\r\n")
        SocketBS.sendAll connection (responseHeaders <> responseBody)
    action endpoint requestRef `finally` killThread worker
  where
    acquire = do
      listener <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      Socket.setSocketOption listener Socket.ReuseAddr 1
      Socket.bind listener
        (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen listener 1
      address <- Socket.getSocketName listener
      port <- case address of
        Socket.SockAddrInet value _ -> pure value
        _ -> throwIO (GateFailure "loopback server did not bind IPv4")
      requestRef <- newEmptyMVar
      pure (listener, "http://127.0.0.1:" <> T.pack (show port) <> "/v1/responses", requestRef)
    release (listener, _, _) = Socket.close listener

receiveHTTPRequest :: Socket.Socket -> IO BS.ByteString
receiveHTTPRequest connection = receiveHeaders BS.empty
  where
    receiveHeaders accumulated = do
      chunk <- SocketBS.recv connection 4096
      when (BS.null chunk) (throwIO (GateFailure "loopback request closed before headers"))
      let combined = accumulated <> chunk
          (headerBytes, markerAndBody) = BSC.breakSubstring "\r\n\r\n" combined
      if BS.null markerAndBody
        then receiveHeaders combined
        else do
          let bodyStart = BS.drop 4 markerAndBody
              contentLength = parseContentLength headerBytes
          receiveBody (headerBytes <> "\r\n\r\n") contentLength bodyStart

    receiveBody headers wanted body
      | BS.length body >= wanted = pure (headers <> BS.take wanted body)
      | otherwise = do
          chunk <- SocketBS.recv connection (wanted - BS.length body)
          when (BS.null chunk) (throwIO (GateFailure "loopback request closed before body"))
          receiveBody headers wanted (body <> chunk)

parseContentLength :: BS.ByteString -> Int
parseContentLength headerBytes =
  case [value
       | line <- BSC.lines headerBytes
       , let (name, rawValue) = BSC.break (== ':') line
       , BSC.map toAsciiLower name == "content-length"
       , let cleaned = BSC.dropWhile (`elem` [' ', '\t', ':']) rawValue
       , Just (value, _) <- [BSC.readInt cleaned]
       ] of
    [value] -> value
    _ -> 0

toAsciiLower :: Char -> Char
toAsciiLower c
  | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
  | otherwise = c

countStatus :: EntryStatus -> [EntryStatus] -> Int
countStatus wanted = length . filter (== wanted)

validateCommandDoc :: CommandDoc -> IO ()
validateCommandDoc doc = do
  let specs = commandDocArgs doc
  gateAssert ("duplicate command argument docs: " ++ T.unpack (commandDocName doc))
    (null (duplicates (map argName specs)))
  gateAssert ("empty command enum: " ++ T.unpack (commandDocName doc))
    (all enumNonEmpty specs)
  gateAssert ("undocumented command result: " ++ T.unpack (commandDocName doc))
    (not (null (commandDocResults doc)))
  gateAssert ("fixture omits required command argument: " ++ T.unpack (commandDocName doc))
    (all (fixtureContains (commandDocFixtureArgs doc)) [argName spec | spec <- specs, argReq spec])

validateQueryDoc :: QueryDoc -> IO ()
validateQueryDoc doc = do
  let specs = queryDocArgs doc
  gateAssert ("duplicate query argument docs: " ++ T.unpack (queryDocName doc))
    (null (duplicates (map argName specs)))
  gateAssert ("empty query enum: " ++ T.unpack (queryDocName doc))
    (all enumNonEmpty specs)
  gateAssert ("undocumented query result: " ++ T.unpack (queryDocName doc))
    (not (null (queryDocResults doc)))
  gateAssert ("fixture omits required query argument: " ++ T.unpack (queryDocName doc))
    (all (fixtureContains (queryDocFixtureArgs doc)) [argName spec | spec <- specs, argReq spec])

enumNonEmpty :: ArgSpec -> Bool
enumNonEmpty spec = case argType spec of
  AEnum values -> not (null values)
  _ -> True

fixtureContains :: [CmdArg] -> Text -> Bool
fixtureContains args wanted = any ((== wanted) . cmdArgName) args

assertValidCommand :: CommandDoc -> CmdResult -> IO ()
assertValidCommand command result = case (commandDocStatus command, result) of
  (Wired, CmdSucceeded _) -> pure ()
  (FixtureOnly, CmdSucceeded _) -> pure ()
  (ExpectedStub, CmdNotImplemented name) ->
    gateAssert "stub returned wrong command name" (name == commandDocName command)
  _ -> throwIO (GateFailure ("fixture-valid command result mismatch: "
       ++ T.unpack (commandDocName command) ++ " -> " ++ show result))

assertValidQuery :: QueryDoc -> QueryResult -> IO ()
assertValidQuery query result = case (queryDocStatus query, result) of
  (Wired, QueryRows _) -> pure ()
  (FixtureOnly, QueryRows _) -> pure ()
  (ExpectedStub, QueryNotImplemented name) ->
    gateAssert "stub returned wrong query name" (name == queryDocName query)
  _ -> throwIO (GateFailure ("fixture-valid query result mismatch: "
       ++ T.unpack (queryDocName query) ++ " -> " ++ show result))

assertWiredQueryBehavior :: QueryDoc -> QueryResult -> IO ()
assertWiredQueryBehavior query result = case queryDocStatus query of
  ExpectedStub -> pure ()
  FixtureOnly -> pure ()
  Wired -> case result of
    QueryRows rows -> gateAssert
      ("wired query exact oracle: " ++ T.unpack (queryDocName query))
      (rows == expectedRows (queryDocName query))
    _ -> throwIO (GateFailure ("wired query did not return rows: "
      ++ T.unpack (queryDocName query)))
  where
    itemRow name itemId assetType inventoryType description =
      [ CmdText "kind" "item"
      , CmdText "name" name
      , CmdText "id" itemId
      , CmdInt "asset_type" assetType
      , CmdInt "inventory_type" inventoryType
      , CmdText "description" description
      ]
    expectedRows "inv.search" =
      [ itemRow "Gate Jacket" "gate-worn" 5 18 "Gate red jacket"
      , itemRow "Gate Parcel" "gate-recent" 6 6 "Gate recent object"
      , [ CmdText "kind" "folder"
        , CmdText "name" "Gate Wardrobe"
        , CmdText "id" "gate-folder"
        , CmdInt "asset_type" (-1)
        , CmdInt "inventory_type" 5
        , CmdText "description" ""
        ]
      , [ CmdText "kind" "folder"
        , CmdText "name" "gate-empty"
        , CmdText "id" "gate-outfit"
        , CmdInt "asset_type" (-1)
        , CmdInt "inventory_type" 47
        , CmdText "description" ""
        ]
      ]
    expectedRows "inv.worn" =
      [itemRow "Gate Jacket" "gate-worn" 5 18 "Gate red jacket"]
    expectedRows "inv.recent" =
      [itemRow "Gate Parcel" "gate-recent" 6 6 "Gate recent object"]
    expectedRows "outfit.list" =
      [[CmdText "name" "gate-empty", CmdInt "item_count" 0]]
    expectedRows "landmark.list" =
      [ [ CmdText "name" "Gate Home", CmdText "category" "Home"
        , CmdText "description" "Gate Region (64, 96, 32)"
        ]
      , [ CmdText "name" "Quiet Lookout", CmdText "category" "Other"
        , CmdText "description" "Quiet Region (32, 48, 20)"
        ]
      ]
    -- Landmarks C1: a server landmark has no region until its asset is read (P4).
    expectedRows "region.population" = []
    expectedRows "nearby.avatars" =
      [ [ CmdText "uuid" "gate-self", CmdText "name" "Gate Owner"
        , CmdFloat "x" 128, CmdFloat "y" 128, CmdFloat "z" 24
        , CmdBool "is_self" True
        ]
      , [ CmdText "uuid" "gate-friend", CmdText "name" "Gate Friend"
        , CmdFloat "x" 132, CmdFloat "y" 129, CmdFloat "z" 24
        , CmdBool "is_self" False
        ]
      ]
    expectedRows "place.here" =
      [ [CmdText "kind" "region", CmdText "name" "Gate Region"]
      , [CmdText "kind" "parcel", CmdText "name" "Gate Parcel"]
      ]
    expectedRows "parcel.music" =
      [[ CmdText "stream_url" "https://gate.example/music"
       , CmdBool "available" True
       , CmdBool "playing" True
       , CmdBool "muted" False
       ]]
    expectedRows unknown = error ("missing query oracle: " ++ T.unpack unknown)

assertWiredCommandBehavior :: GateHarness -> CommandDoc -> CmdResult -> IO ()
assertWiredCommandBehavior harness command _ = case commandDocStatus command of
  ExpectedStub -> do
    digest <- stateDigest harness
    gateAssert ("stub emitted intent: " ++ T.unpack (commandDocName command))
      (null (sdIntents digest))
  FixtureOnly -> pure ()
  Wired -> do
    panels <- readIORef (gsPanelOpen (ghState harness))
    layout <- readIORef (gsDockLayout (ghState harness))
    intents <- readIORef (ghIntents harness)
    case commandDocName command of
      "ui.panel.toggle" -> do
        gateAssert "ui.panel.toggle exact state" (Map.lookup "Console" panels == Just True)
        gateAssert "ui.panel.toggle emitted intent" (null intents)
      "ui.dock" -> do
        gateAssert "ui.dock exact slot" (dlSlots layout == Map.singleton DockTL "Console")
        gateAssert "ui.dock exact open state" (Map.lookup "Console" panels == Just True)
        gateAssert "ui.dock emitted intent" (null intents)
      "ui.float" -> do
        gateAssert "ui.float retained a dock assignment"
          ("Console" `notElem` Map.elems (dlSlots layout))
        gateAssert "ui.float exact open state" (Map.lookup "Console" panels == Just True)
        gateAssert "ui.float emitted intent" (null intents)
      "ui.layout.preset" -> do
        let openNames = Set.fromList [name | (name, True) <- Map.toList panels]
        gateAssert "ui.layout.preset exact slots"
          (dlSlots layout == Map.singleton DockBL "Chat")
        gateAssert "ui.layout.preset exact open set"
          (openNames == Set.fromList ["Chat", "DockManager", "MenuBar", "StatsBar", "Toolbar"])   -- [BARS-STAY]
        gateAssert "ui.layout.preset emitted intent" (null intents)
      "ui.search" -> do
        gateAssert "ui.search exact open state" (Map.lookup "Search" panels == Just True)
        gateAssert "ui.search exact intent" (intents == [SearchIntent SearchEvents "live music"])
      "camera.focus" -> gateAssert "camera.focus exact intent"
        (intents == [FocusIntent (128, 128, 25)])
      "tp.home" -> gateAssert "tp.home exact intent" (intents == [TeleportHomeIntent])
      "tp.landmark" -> gateAssert "tp.landmark exact intent"
        (intents == [TeleportLandmarkIntent "Gate Home" "gate-lm-home-asset"])
      "tp.region" -> gateAssert "tp.region exact default intent"
        (intents == [TeleportRegionIntent "Gate Region" 128 128 30])
      "outfit.wear" -> gateAssert "outfit.wear exact intent"
        (intents == [WearOutfitIntent "gate-empty" 0])
      "outfit.save" -> gateAssert "outfit.save exact intent"
        (intents == [SaveOutfitIntent "gate-saved"])
      "avatar.stand" -> gateAssert "avatar.stand exact intent" (intents == [StandIntent])
      "avatar.fly" -> gateAssert "avatar.fly exact intent" (intents == [FlyIntent])
      "avatar.hover" -> gateAssert "avatar.hover exact intent" (intents == [HoverIntent 0.25])
      unknown -> throwIO (GateFailure ("wired command lacks exact oracle: " ++ T.unpack unknown))

exerciseCommandNegatives :: CommandDoc -> IO ()
exerciseCommandNegatives command = do
  let specs = commandDocArgs command
      fixture = commandDocFixtureArgs command
      requiredNames = [argName spec | spec <- specs, argReq spec]
  forM_ requiredNames $ \name ->
    assertCommandInvalid (commandDocName command) (filter ((/= name) . cmdArgName) fixture)
      ("missing required " ++ T.unpack name)
  case fixture of
    firstArg:_ -> assertCommandInvalid (commandDocName command) (firstArg : fixture) "duplicate argument"
    [] -> pure ()
  case firstPresentSpec specs fixture of
    Just spec -> assertCommandInvalid (commandDocName command)
      (replaceArg (argName spec) (wrongConstructor spec) fixture) "wrong constructor"
    Nothing -> pure ()
  forM_ [spec | spec <- specs, isEnum spec, fixtureContains fixture (argName spec)] $ \spec ->
    assertCommandInvalid (commandDocName command)
      (replaceArg (argName spec) (CmdText (argName spec) "__outside_enum__") fixture)
      "out-of-domain enum"
  when (commandDocName command == "avatar.hover") $
    assertCommandInvalid (commandDocName command) [CmdFloat "height" 3] "out-of-domain range"
  when (commandDocName command == "tp.landmark") $ do
    assertCommandInvalid "tp.landmark" [CmdText "name" ""] "empty landmark"
    assertCommandInvalid "tp.landmark" [CmdText "name" "unknown"] "unknown landmark"
    spacedHarness <- newGateHarness
    spacedResult <- runCommand (ghSurface spacedHarness) "tp.landmark"
      [CmdText "name" "  GATE HOME  "]
    spacedIntents <- readIORef (ghIntents spacedHarness)
    gateAssert "tp.landmark spaces-in-name exact lookup failed"
      (spacedResult == CmdSucceeded "teleport requested for landmark: Gate Home"
        && spacedIntents ==
          [TeleportLandmarkIntent "Gate Home" "gate-lm-home-asset"])
    -- Landmarks C1 (Envy's call): Ellie reads the account's Landmarks folder ONLY. A place
    -- that exists only in the old local bookmarks or the favorites bar is not found.
    localOnlyHarness <- newGateHarness
    writeIORef (gsOldLocalBookmarks (ghState localOnlyHarness))
      [Landmark "Old Only Pier" "Harbor Region" 12 34 8 ""]
    writeIORef (gsFavorites (ghState localOnlyHarness))
      [Landmark "Favorite Only Dock" "Harbor Region" 12 34 8 "Favorites"]
    oldOnlyResult <- runCommand (ghSurface localOnlyHarness) "tp.landmark"
      [CmdText "name" "old only pier"]
    favOnlyResult <- runCommand (ghSurface localOnlyHarness) "tp.landmark"
      [CmdText "name" "favorite only dock"]
    localOnlyIntents <- readIORef (ghIntents localOnlyHarness)
    gateAssert "tp.landmark consulted a local-only place (old bookmarks / favorites)"
      (isCmdInvalid oldOnlyResult && isCmdInvalid favOnlyResult && null localOnlyIntents)
    fuzzyHarness <- newGateHarness
    fuzzyResult <- runCommand (ghSurface fuzzyHarness) "tp.landmark"
      [CmdText "name" "quiet lokout"]
    fuzzyIntents <- readIORef (ghIntents fuzzyHarness)
    gateAssert "tp.landmark edit-distance fallback failed"
      (fuzzyResult == CmdSucceeded "teleport requested for landmark: Quiet Lookout"
        && fuzzyIntents ==
          [TeleportLandmarkIntent "Quiet Lookout" "gate-lm-quiet-asset"])
    harness <- newGateHarness
    modifyIORef' (gsServerLandmarks (ghState harness)) $ \s -> s
      { slmRows = ServerLandmark "Gate House" "Other Region (1, 2, 3)" "gate-lm-house-item"
                    "gate-lm-house-asset" "Other" Nothing : slmRows s }
    before <- stateDigest harness
    result <- runCommand (ghSurface harness) "tp.landmark" [CmdText "name" "gate"]
    after <- stateDigest harness
    case result of
      CmdInvalidArgs message -> gateAssert "tp.landmark disambiguation is not in character"
        ("which one should we visit" `T.isInfixOf` T.toCaseFold message)
      _ -> throwIO (GateFailure ("tp.landmark accepted ambiguous landmark: "
        ++ show result))
    gateAssert "tp.landmark ambiguous match emitted intent"
      (sdIntents before == sdIntents after)
  when (commandDocName command == "tp.region") $ do
    assertCommandInvalid "tp.region" [CmdText "region" ""] "empty region"
    assertCommandInvalid "tp.region"
      [CmdText "region" "Gate Region", CmdFloat "x" (-1)] "negative x"
    assertCommandInvalid "tp.region"
      [CmdText "region" "Gate Region", CmdFloat "y" 257] "oversized y"
    assertCommandInvalid "tp.region"
      [CmdText "region" "Gate Region", CmdFloat "z" 4097] "oversized z"
    assertCommandInvalid "tp.region"
      [CmdText "region" "Gate Region", CmdFloat "x" (0 / 0)] "non-finite x"
  assertCommandInvalid (commandDocName command) (fixture ++ [CmdBool "__unexpected" True])
    "unexpected argument"

exerciseQueryNegatives :: QueryDoc -> IO ()
exerciseQueryNegatives query = do
  let specs = queryDocArgs query
      fixture = queryDocFixtureArgs query
      requiredNames = [argName spec | spec <- specs, argReq spec]
  forM_ requiredNames $ \name ->
    assertQueryInvalid (queryDocName query) (filter ((/= name) . cmdArgName) fixture)
      ("missing required " ++ T.unpack name)
  case fixture of
    firstArg:_ -> assertQueryInvalid (queryDocName query) (firstArg : fixture) "duplicate argument"
    [] -> pure ()
  case firstPresentSpec specs fixture of
    Just spec -> assertQueryInvalid (queryDocName query)
      (replaceArg (argName spec) (wrongConstructor spec) fixture) "wrong constructor"
    Nothing -> pure ()
  forM_ [spec | spec <- specs, isEnum spec, fixtureContains fixture (argName spec)] $ \spec ->
    assertQueryInvalid (queryDocName query)
      (replaceArg (argName spec) (CmdText (argName spec) "__outside_enum__") fixture)
      "out-of-domain enum"
  assertQueryInvalid (queryDocName query) (fixture ++ [CmdBool "__unexpected" True])
    "unexpected argument"

exerciseUnknownNames :: IO ()
exerciseUnknownNames = do
  harness <- newGateHarness
  before <- stateDigest harness
  commandResult <- runCommand (ghSurface harness) "unknown.command" []
  queryResult <- runQuery (ghSurface harness) "unknown.query" []
  after <- stateDigest harness
  gateAssert "unknown command typed result"
    (commandResult == CmdNotFound "unknown.command")
  gateAssert "unknown query typed result"
    (queryResult == QueryNotFound "unknown.query")
  gateAssert "unknown names mutated state/intent" (before == after)

assertCommandInvalid :: Text -> [CmdArg] -> String -> IO ()
assertCommandInvalid name args label = do
  harness <- newGateHarness
  before <- stateDigest harness
  result <- runCommand (ghSurface harness) name args
  after <- stateDigest harness
  case result of
    CmdInvalidArgs _ -> pure ()
    _ -> throwIO (GateFailure (T.unpack name ++ " accepted " ++ label ++ ": " ++ show result))
  gateAssert (T.unpack name ++ " mutated on " ++ label) (before == after)

assertQueryInvalid :: Text -> [CmdArg] -> String -> IO ()
assertQueryInvalid name args label = do
  harness <- newGateHarness
  before <- stateDigest harness
  result <- runQuery (ghSurface harness) name args
  after <- stateDigest harness
  case result of
    QueryInvalidArgs _ -> pure ()
    _ -> throwIO (GateFailure (T.unpack name ++ " accepted " ++ label ++ ": " ++ show result))
  gateAssert (T.unpack name ++ " mutated on " ++ label) (before == after)

cmdArgName :: CmdArg -> Text
cmdArgName (CmdText name _) = name
cmdArgName (CmdInt name _) = name
cmdArgName (CmdFloat name _) = name
cmdArgName (CmdBool name _) = name
cmdArgName (CmdUUID name _) = name

firstPresentSpec :: [ArgSpec] -> [CmdArg] -> Maybe ArgSpec
firstPresentSpec specs fixture =
  listToMaybe [spec | spec <- specs, fixtureContains fixture (argName spec)]

wrongConstructor :: ArgSpec -> CmdArg
wrongConstructor spec = case argType spec of
  ABool -> CmdText (argName spec) "wrong"
  _ -> CmdBool (argName spec) True

replaceArg :: Text -> CmdArg -> [CmdArg] -> [CmdArg]
replaceArg name replacement args =
  replacement : filter ((/= name) . cmdArgName) args

isEnum :: ArgSpec -> Bool
isEnum spec = case argType spec of
  AEnum _ -> True
  _ -> False


-- Panel suite --------------------------------------------------------------

allSlots :: [DockSlot]
allSlots = [DockTL, DockBL, DockTR, DockBR]

emptyLayout :: DockLayout
emptyLayout = DockLayout Map.empty Map.empty

-- 2026-09-20 (dC, R95a): the dock SLOT-WIDTH invariant, in its own suite so it can be run even
-- when the panel suite is red from unrelated manifest drift (it is: other lanes' panels have
-- outgrown its inventory assertions). Run it with `m31-gate-phase01 dock`.
--
-- 'dlSlotWidths' was written only when a slot was EMPTY, so a panel docking into a slot that had
-- ever held a narrower one inherited that stale width: WorldMap (panelDockWidth = 700px) into a
-- slot remembered at 350px rendered at exactly HALF its intended width, and kept it across saves.
-- That is the owner's gate report on the R93c dock fix ("on dock the panel starts at half the
-- width I want"; cf. his 09-15 "panels need to be 2x the size").
-- | GUI-2 (2026-09-20): the owner's report was "pull-out then dock BREAKS docking". Whatever the
-- screen symptom was, the ARRANGEMENT contract is checkable without a viewer: docking a panel, pulling
-- it out and docking it again must leave exactly the same layout, must queue a float request then a
-- dock request, and must clear the GUI-1 pull-out size one-shot (a stale one-shot is the prime suspect
-- for the break, because it is a size command fighting the dock rect).
dockFloatDockSuite :: IO ()
dockFloatDockSuite = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  -- 1. dock
  ok1 <- dockNamedPanel gs "Chat" DockBL
  gateAssert "gui2.dock.returns-true" ok1
  dl1 <- readIORef (gsDockLayout gs)
  gateAssert "gui2.dock.slot" (Map.lookup DockBL (dlSlots dl1) == Just "Chat")
  req1 <- readIORef (gsPanelPlacementRequests gs)
  gateAssert "gui2.dock.request-queued"
    (RequestPanelDock "Chat" DockBL False `elem` req1)
  -- 2. pull out
  ok2 <- floatNamedPanel gs "Chat"
  gateAssert "gui2.float.returns-true" ok2
  dl2 <- readIORef (gsDockLayout gs)
  gateAssert "gui2.float.slot-cleared" (Map.lookup DockBL (dlSlots dl2) /= Just "Chat")
  req2 <- readIORef (gsPanelPlacementRequests gs)
  gateAssert "gui2.float.request-queued" (RequestPanelFloat "Chat" `elem` req2)
  -- 3. dock it AGAIN: this is the step the owner says is broken
  ok3 <- dockNamedPanel gs "Chat" DockBL
  gateAssert "gui2.redock.returns-true" ok3
  dl3 <- readIORef (gsDockLayout gs)
  gateAssert "gui2.redock.slot" (Map.lookup DockBL (dlSlots dl3) == Just "Chat")
  gateAssert "gui2.redock.same-arrangement" (dlSlots dl3 == dlSlots dl1)
  gateAssert "gui2.redock.same-widths" (dlSlotShares dl3 == dlSlotShares dl1)
  req3 <- readIORef (gsPanelPlacementRequests gs)
  gateAssert "gui2.redock.request-queued"
    (RequestPanelDock "Chat" DockBL False `elem` req3)
  -- 4. the GUI-1 one-shot must be clear, or the next pull-out would skip re-applying its own size
  marks <- readIORef (gsFloatSizeApplied gs)
  gateAssert "gui2.redock.float-oneshot-cleared" (Map.notMember "Chat" marks)

-- DOCKBUG (lane-GUI 2026-12-13, Envy GO on DOCKBUG_PAPER 10DDBEDB). The owner, alpha 6: "sometimes the
-- docking breaks and the window snaps to this part of the screen. After this happens docking for it is
-- broken for the session, at least in that corner." A dock request into the corner the panel ALREADY held
-- sent FloatWindow (the engine moves the window to its cascade spot) and no slot rect, because the
-- force-once memo still matched. Driven through the real renderAllPanels and the real drop event.
-- POS: a same-corner dock request, and a drag-off-and-drop-back on the same corner's wedge, each re-send
--      the slot rect (Always pair) AFTER the FloatWindow, so the rect wins.
-- NEG: frames with no request send no Always pair for the panel (R93c: a docked panel can still be
--      dragged), and the OLD rule (memo kept across a request) is a pure model this check rejects: it
--      leaves the memo hit, i.e. the float alone, i.e. the cascade spot.
dockRedockSameSlotSuite :: IO ()
dockRedockSameSlotSuite = do
  inventory <- newInventoryState
  -- Chat starts OPEN and floating, so the dock frame's only change is the dock itself
  gs <- newGUIStateWith (Map.insert "Chat" True PanelSpec.defaultPanelState)
  chatId <- maybe (throwIO (GateFailure "Chat has no window id")) pure
    (PanelSpec.expectedCloseId =<< PanelSpec.lookupPanelSpec "Chat")
  let render = renderAllPanels gs (landmarksGateContext inventory)
      chatFloat = FloatWindow (panelFloatWindowName "Chat")
      isForcedCmd c = case c of
        SetWindowPosAlways _ _  -> True
        SetWindowSizeAlways _ _ -> True
        _                       -> False
      forced cs = filter isForcedCmd cs
      indexOf x cs = lookup x (zip cs [0 :: Int ..])
      -- the rect pair is sent, and after the float (the engine applies them in order; the later wins)
      rectAfterFloat pair cs =
        case (indexOf chatFloat cs, mapM (`indexOf` cs) pair) of
          (Just f, Just is) -> all (> f) is
          _                 -> False
  -- settle any first-frame placement, so the diff below is Chat's alone
  _ <- render
  _ <- render
  ok1 <- dockNamedPanel gs "Chat" DockBL
  gateAssert "dockbug.first-dock" ok1
  first <- render
  quiet1 <- render
  let slotPair = filter (`notElem` forced quiet1) (forced first)
      pairShape = case slotPair of
        [SetWindowPosAlways x _, SetWindowSizeAlways w h] -> x == 0 && w > 0 && h > 0
        _                                                 -> False
  gateAssert ("dockbug.first-dock-forces-bl-rect: " ++ show slotPair) pairShape
  gateAssert "dockbug.first-dock-rect-after-float" (rectAfterFloat slotPair first)
  gateAssert "dockbug.neg.quiet-frame-no-force" (not (any (`elem` forced quiet1) slotPair))
  -- POS 1: a same-corner request (/dock, the Dock Manager button): the owner's broken step
  ok2 <- dockNamedPanel gs "Chat" DockBL
  gateAssert "dockbug.redock.returns-true" ok2
  redock <- render
  gateAssert ("dockbug.pos.redock-same-corner-resends-rect: " ++ show (forced redock))
    (rectAfterFloat slotPair redock)
  quiet2 <- render
  gateAssert "dockbug.neg.quiet-after-redock-no-force" (not (any (`elem` forced quiet2) slotPair))
  -- POS 2: drag it off a bit and drop it back on the same corner's wedge (the engine's drop event)
  processUIEvents gs [PanelDroppedOnCorner chatId (dockSlotToWire DockBL)]
  dropped <- render
  gateAssert ("dockbug.pos.drop-back-same-corner-resends-rect: " ++ show (forced dropped))
    (rectAfterFloat slotPair dropped)
  dlAfter <- readIORef (gsDockLayout gs)
  gateAssert "dockbug.drop-back.slot-kept" (Map.lookup DockBL (dlSlots dlAfter) == Just "Chat")
  quiet3 <- render
  gateAssert "dockbug.neg.quiet-after-drop-no-force" (not (any (`elem` forced quiet3) slotPair))
  -- NEG: the old rule as a pure model. The memo holds Chat's BL key now; a Chat dock request must make it
  -- MISS (forced). Keeping the memo (old) leaves it hit, which is the float-to-cascade-spot the owner saw.
  applied <- readIORef (gsDockApplied gs)
  let reqs = [RequestPanelDock "Chat" DockBL False]
      oldRule _ m = m
      forcesChat rule = Map.notMember "Chat" (rule reqs applied)
  gateAssert "dockbug.memo-held-before-request" (Map.member "Chat" applied)
  gateAssert "dockbug.pos.new-rule-forces" (forcesChat forgetRedockedRects)
  gateAssert "dockbug.neg.old-rule-rejected (memo kept = float only)" (not (forcesChat oldRule))
  gateAssert "dockbug.only-requested-key-forgotten"
    (forgetRedockedRects reqs applied == Map.delete "Chat" applied)
  gateAssert "dockbug.float-request-forgets-nothing"
    (forgetRedockedRects [RequestPanelFloat "Chat"] applied == applied)
  putStrLn ("DOCKBUG_REDOCK_GATE PASS rect=" ++ show slotPair
            ++ " redock=rect-after-float drop-back=rect-after-float quiet=no-force(3)"
            ++ " neg=old-rule-keeps-memo(float-only)")

dockSlotWidthSuite :: IO ()
dockSlotWidthSuite = do
  widthRef <- newIORef (DockLayout Map.empty Map.empty)
  dockPanel widthRef "Chat" DockBL
  narrow <- readIORef widthRef
  gateAssert "dock.width.narrow-occupant"
    (Map.lookup DockBL (dlSlotShares narrow) == Just (pxToDockShare 700))   -- GUI-3: 2 x 350, on the 3840 base
  dockPanel widthRef "WorldMap" DockBL
  wide <- readIORef widthRef
  gateAssert "dock.width.wide-occupant-replaces-stale"
    (Map.lookup DockBL (dlSlotShares wide) == Just (pxToDockShare 1400))   -- GUI-3: 2 x 700
  gateAssert "dock.width.one-occupant"
    (Map.lookup DockBL (dlSlots wide) == Just "WorldMap")
  dockShareSuite

-- | (B) 2026-11-05 — DOCK SLOTS AS A SHARE OF THE WINDOW (design page 47faa006, Envy READ OK; MUST).
-- The pure rule 'dockSlotWidthPx' = min (W / 2) (max (350 s) (share W)) on every row of the page's
-- table, through the auto-dock shares (default / 525-class / 700-class) and through 'dockSlotRect';
-- 3840 x 1.5 = 700 / 1050 / 1400 EXACTLY (Yeuph's box unchanged); the W / 2 cap at a tiny window,
-- both sides of the middle; and a legacy dock_layout line Width.<slot>=700 reading as 700 / 3840 =
-- 0.182 -> 350 at 1136.  The 1366 x 1 525-class cell is 374: 1050 x 1366 / 3840 = 373.52 rounds up
-- (the page printed it truncated, 373).
dockShareSuite :: IO ()
dockShareSuite = do
  let classes = ["Chat", "Inventory", "WorldMap"] :: [Text]
      table :: [(Float, Float, [Float])]
      table =
        [ (1136, 1,   [350, 350, 414])
        , (1366, 1,   [350, 374, 498])
        , (1920, 1,   [350, 525, 700])
        , (2560, 1,   [467, 700, 933])
        , (3840, 1.5, [700, 1050, 1400])
        ]
      tag w s = show (round w :: Int) ++ "x" ++ show s
  forM_ table $ \(w, s, expected) -> do
    let byRule = [dockSlotWidthPx w s (panelDockShare pn) | pn <- classes]
        byRect = [ rw | pn <- classes
                 , let dl = DockLayout (Map.fromList [(DockBL, pn)]) (Map.fromList [(DockBL, panelDockShare pn)])
                       (_, _, rw, _) = dockSlotRect 0 1000 w s dl DockBL ]
    gateAssert ("dock.share.table." ++ tag w s ++ " (actual " ++ show byRule ++ ", expected " ++ show expected ++ ")")
      (byRule == expected)
    gateAssert ("dock.share.rect." ++ tag w s ++ " (actual " ++ show byRect ++ ")") (byRect == expected)
    putStrLn ("CHECK dock.share." ++ tag w s ++ " PASS " ++ show byRule)
  -- 3840 x 1.5, exactly the px every auto-dock slot had before shares.
  gateAssert "dock.share.3840x1.5-exact"
    ([dockSlotWidthPx 3840 1.5 (panelDockShare pn) | pn <- classes] == [700, 1050, 1400])
  -- The W / 2 cap: at a tiny window the 350 x s floor would cross the middle; the cap wins, and a left
  -- slot ends at or before the middle while a right one starts at or after it.
  forM_ [(500, 1), (601, 1), (300, 1.5), (1136, 2)] $ \(w, s) ->
    forM_ classes $ \pn -> do
      let dl = DockLayout (Map.fromList [(DockBL, pn), (DockBR, pn)])
                          (Map.fromList [(DockBL, panelDockShare pn), (DockBR, panelDockShare pn)])
          (lx, _, lw, _) = dockSlotRect 0 1000 w s dl DockBL
          (rx, _, rw, _) = dockSlotRect 0 1000 w s dl DockBR
          half = fromIntegral (floor (w / 2) :: Int)
      gateAssert ("dock.share.half-cap." ++ tag w s ++ "." ++ T.unpack pn
                  ++ " (left " ++ show (lx, lw) ++ ", right " ++ show (rx, rw) ++ ")")
        (lw == half && rw == half && lx + lw <= w / 2 && rx >= w / 2)
  -- Legacy files: Width.<slot>=<px> reads as px / 3840; a Share. line for the same slot wins.
  let legacy = dockSharesFromLines ["Slot.DockBL=Friends", "Width.DockBL=700.0"]
      legacyShare = Map.lookup DockBL legacy
  gateAssert ("dock.share.legacy-width-700 (actual " ++ show legacyShare ++ ")")
    (legacyShare == Just (pxToDockShare 700) && fmap showDockShare legacyShare == Just "0.182")
  gateAssert "dock.share.legacy-width-700-at-1136"
    (fmap (dockSlotWidthPx 1136 1) legacyShare == Just 350)
  gateAssert "dock.share.share-line-wins"
    (Map.lookup DockBL (dockSharesFromLines ["Width.DockBL=700.0", "Share.DockBL=0.25"]) == Just 0.25)
  -- Through the real file path: a dock_layout.txt from before shares loads to the class share, and is
  -- saved back as Share. only.
  withFreshDirectory "dock-share-legacy" $ \_ -> do
    BSC.writeFile "dock_layout.txt" "Slot.DockBL=Friends\nWidth.DockBL=700.0\n"
    loaded <- loadDockLayout "dock_layout.txt"
    gateAssert "dock.share.legacy-file.slot" (Map.lookup DockBL (dlSlots loaded) == Just "Friends")
    let (_, _, lw, _) = dockSlotRect 0 1000 1136 1 loaded DockBL
    gateAssert ("dock.share.legacy-file.width-1136 (actual " ++ show lw ++ ")") (lw == 350)
    ref <- newIORef loaded
    saveDockLayout ref "dock_layout.2.txt"
    saved <- BSC.readFile "dock_layout.2.txt"
    gateAssert ("dock.share.saves-share-not-width (saved " ++ show saved ++ ")")
      (BSC.isInfixOf "Share.DockBL=" saved && not (BSC.isInfixOf "Width." saved))
  -- A corner from a version in which the window "Upload a model" could still be docked: it is empty now, and the other one stays.
  withFreshDirectory "dock-slot-not-dockable" $ \_ -> do
    BSC.writeFile "dock_layout.txt" "Slot.DockTL=MeshUpload\nSlot.DockBL=Friends\n"
    loaded <- loadDockLayout "dock_layout.txt"
    gateAssert ("dock.slot.not-dockable-is-left-out (actual " ++ show (Map.toList (dlSlots loaded)) ++ ")")
      (dlSlots loaded == Map.singleton DockBL "Friends")
  putStrLn "CHECK dock.share PASS (table, 3840x1.5 exact, half cap, legacy Width.700 -> 0.182 -> 350 at 1136)"

-- GUI-6 (2026-09-20, dC): the three asks of the Panels pass that are machine-checkable
-- without a viewer.  (1) The Engine checkbox exists in the Panels panel and its value is the
-- engine's flag, both ways.  (2) The Panels chrome's launch rect is a FULL-HEIGHT LEFT
-- column at the owner's docked width (2 x the panel default, floor 350 -> 700 for a panel
-- with no width of its own).  (3) The bottom-bar Panels button routes to the Panels toggle
-- AND the toggle clears the force-once rect memo, which is what makes it re-launch docked.
-- | DRAW-RANGE GUARD (2026-09-21, dC): the guard is engine-side, so the gate asserts its source is
-- present and that the opt-out token is spelled as documented. Non-vacuous: the sources must exist,
-- which also pins "run the gate from the repo root". The runtime contract (skip on violation, one line
-- per mesh) is exercised by the leg's [DRAWRANGE-SUM] line, not by this suite.
drawRangeGuardSuite :: IO ()
drawRangeGuardSuite = do
  let vkPath = "engine/vk_engine.cpp"
  haveVk <- doesFileExist vkPath
  gateAssert "guard.source-present (gate must run from the repo root)" haveVk
  vkTxt <- if haveVk then readFile vkPath else pure ""
  gateAssert "guard.markers-in-vk_engine"
    (haveVk && isInfixOf "OPENGIRL_DRAWRANGE_GUARD" vkTxt && isInfixOf "[DRAWRANGE]" vkTxt
             && isInfixOf "drgExtentBad" vkTxt && isInfixOf "getBufferRange" vkTxt)
  let rmPath = "engine/resource_manager.h"
  haveRm <- doesFileExist rmPath
  gateAssert "guard.resource_manager-present" haveRm
  rmTxt <- if haveRm then readFile rmPath else pure ""
  gateAssert "guard.bytesForHandle-accessor" (haveRm && isInfixOf "getBufferRange" rmTxt)
  putStrLn ("CHECK guard.drawrange PASS vk=" ++ show haveVk ++ " rm=" ++ show haveRm
            ++ " vkBytes=" ++ show (length vkTxt))

gui6ChromeSuite :: IO ()
gui6ChromeSuite = do
  let cmdsOn  = renderPanelControl Map.empty True
      cmdsOff = renderPanelControl Map.empty False
      engineCbs cs = [c | c <- cs, isEngineCb c]
      isEngineCb (Checkbox 19250 _ _) = True
      isEngineCb _                    = False
  gateAssert "gui6.panels.engine-checkbox-present" (length (engineCbs cmdsOn) == 1)
  gateAssert "gui6.panels.engine-checkbox-on"
    (engineCbs cmdsOn == [Checkbox 19250 "Engine" True])
  gateAssert "gui6.panels.engine-checkbox-off"
    (engineCbs cmdsOff == [Checkbox 19250 "Engine" False])
  -- (B) 2026-11-05: the column is the default slot SHARE of the window: 700 px at 3840 x 1.5 (as
  -- before), 350 at the kits' 1136 x 1 (was 700, 62 % of the window).
  let (rx, ry, rw, rh) = panelsChromeRect 3840 1.5 46 1000
      (_, _, rwKit, _) = panelsChromeRect 1136 1 46 1000
  gateAssert "gui6.panels.left-anchored" (rx == 0)
  gateAssert "gui6.panels.full-height" (ry == 46 && rh == 1000 - 46)
  gateAssert "gui6.panels.docked-width" (rw == 700)
  gateAssert ("gui6.panels.docked-width-1136 (actual " ++ show rwKit ++ ")") (rwKit == 350)
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  modifyIORef' (gsDockApplied gs) (Map.insert "Panels" (0, 46, 700, 954))
  processUIEvents gs [ButtonClicked 7057]
  open1 <- readIORef (gsPanelOpen gs)
  gateAssert "gui6.panels.bottom-button-toggles" (Map.lookup "Panels" open1 == Just False)
  applied <- readIORef (gsDockApplied gs)
  gateAssert "gui6.panels.rect-memo-cleared" (Map.notMember "Panels" applied)
  -- (B) FIX (2026-09-20, dC -- owner's gate on MASTER CAND 2): THE CHROME MEMO MUST SURVIVE THE
  -- STALE-SLOT SWEEP.  The sweep drops every memo key that is not a dock slot, and "Panels" is
  -- chrome (never a slot), so it was dropped EVERY FRAME: panelsChromeDock then re-emitted
  -- SetWindowPosAlways + SetWindowSizeAlways each frame and the window could not be dragged,
  -- resized or tabbed into another panel.  Both halves are asserted with their values.
  let sweptKeys = staleForcedKeys (Set.fromList ["Chat"]) ["Panels", "Chat", "Friends"]
  gateAssert "gui6.panels.memo-survives-slot-sweep" (sweptKeys == ["Friends"])
  gsP <- newGUIStateWith PanelSpec.defaultPanelState
  keptCmds <- panelsChromeDock gsP 3840 1.5 46 1000
                (Map.fromList [(panelsChromeMemoKey, (0, 46, 700, 954))]) [SetWindowPos 1 2]
  gateAssert "gui6.panels.rect-memo-persists" (keptCmds == [SetWindowPos 1 2])
  -- (C) FIX: ONE bool gates the Engine window.  The second engine-side bool must be gone from the
  -- source and the F1 gate (_enabled) must still be the one that guards the window.  Non-vacuous:
  -- a missing source file fails the first assert, and the second is gated on it existing.
  let overlayPath = "engine/overlay_system.cpp"
  haveOverlay <- doesFileExist overlayPath
  gateAssert "gui6.panels.overlay-source-present (gate must run from the repo root)" haveOverlay
  overlaySrc <- if haveOverlay then readFile overlayPath else pure ""
  gateAssert "gui6.panels.single-engine-bool"
    (haveOverlay && not (isInfixOf "g_engineWindowVisible" overlaySrc))
  gateAssert "gui6.panels.engine-window-is-the-f1-gate" (isInfixOf "if (!_enabled) return;" overlaySrc)
  -- gateAssert is SILENT on success, so the suite prints its own verdict line with the
  -- VALUES it computed -- the numbers, not just "PASS" (harness style: dockCornerDropSuite).
  putStrLn ("CHECK gui6.panels.chrome PASS engine-checkbox=" ++ show (length (engineCbs cmdsOn))
            ++ " rect=" ++ show (rx, ry, rw, rh)
            ++ " button-id=7057 toggled=" ++ show (Map.lookup "Panels" open1)
            ++ " sweep-keeps=" ++ show sweptKeys
            ++ " memo-persists=" ++ show keptCmds
            ++ " single-engine-bool=" ++ show (haveOverlay
                 && not (isInfixOf "g_engineWindowVisible" overlaySrc)))

-- | Backlog (c) (Envy GO 2026-12-08, PANELS_FLOAT_KEEP_DESIGN_r2): a FLOATING Panels keeps the spot the
-- owner gave it. The real panelsChromeDock and renderAllPanels are checked; the NEG is master 8da49a147's
-- rule (Panels.hs:271-282: the Always pair unless the memo holds THIS frame's rect) as a pure model,
-- which the launch and band-change checks must reject. The toggle reopen is KEPT behaviour (master and
-- this branch both force the column once), so it has no NEG.
panelsFloatKeepSuite :: IO ()
panelsFloatKeepSuite = do
  let body = [Separator]
      bandA = (3840, 1.5, 46, 1000) :: (Float, Float, Float, Float)
      bandB = (3840, 1.5, 62, 1000) :: (Float, Float, Float, Float)   -- status bar shown: top 46 -> 62
      rectOf (w, s, t, b) = panelsChromeRect w s t b
      keyOf band = let (x, y, w, h) = rectOf band in (round x, round y, round w, round h) :: (Int, Int, Int, Int)
      (ax, ay, aw, ah) = rectOf bandA
      firstUse = [SetWindowPos ax ay, SetWindowSize aw ah]
      always = [SetWindowPosAlways ax ay, SetWindowSizeAlways aw ah]
      isForced c = case c of
        SetWindowPosAlways _ _  -> True
        SetWindowSizeAlways _ _ -> True
        _                       -> False
      isPosOrSize c = case c of
        SetWindowPos _ _        -> True
        SetWindowSize _ _       -> True
        _                       -> isForced c
      masterRule band applied cmds =
        let (dx, dy, dw, dh) = rectOf band
        in if Map.lookup panelsChromeMemoKey applied == Just (keyOf band) then cmds
           else SetWindowPosAlways dx dy : SetWindowSizeAlways dw dh : cmds
      dockAt gs (w, s, t, b) applied = panelsChromeDock gs w s t b applied body
  -- (1) the decision table
  let table = map (uncurry panelsChromePlacement) [(False, False), (True, False), (False, True), (True, True)]
  gateAssert ("panels.float.table: " ++ show table)
    (table == [ChromeLaunchFirstUse, ChromeKeep, ChromeRelaunchForce, ChromeRelaunchForce])
  -- (2) session launch: FirstUseEver pair, no Always; the memo is set
  gsL <- newGUIStateWith PanelSpec.defaultPanelState
  launched <- dockAt gsL bandA Map.empty
  let launchOk cs = take 2 cs == firstUse && not (any isForced cs)
  gateAssert ("panels.float.launch-firstuse: " ++ show launched) (launchOk launched)
  gateAssert "panels.float.launch-neg-master-rejected" (not (launchOk (masterRule bandA Map.empty body)))
  memoL <- readIORef (gsDockApplied gsL)
  gateAssert "panels.float.launch-memo-set" (Map.lookup panelsChromeMemoKey memoL == Just (keyOf bandA))
  -- (3) a band change after launch sends nothing (status bar, then a window resize)
  let memoA = Map.singleton panelsChromeMemoKey (keyOf bandA)
  statusMoved <- dockAt gsL bandB memoA
  resizedSmall <- dockAt gsL (1136, 1, 46, 700) memoA
  gateAssert ("panels.float.band-change-keeps: " ++ show statusMoved) (statusMoved == body)
  gateAssert ("panels.float.resize-keeps: " ++ show resizedSmall) (resizedSmall == body)
  gateAssert "panels.float.band-change-neg-master-rejected" (masterRule bandB memoA body /= body)
  -- (4) the toggle reopen forces the column ONCE (GUI-6, kept), through the real event path
  gsT <- newGUIStateWith PanelSpec.defaultPanelState
  modifyIORef' (gsDockApplied gsT) (Map.insert panelsChromeMemoKey (keyOf bandA))
  processUIEvents gsT [ButtonClicked 7057]
  processUIEvents gsT [ButtonClicked 7057]
  reopened <- Map.lookup "Panels" <$> readIORef (gsPanelOpen gsT)
  re1 <- dockAt gsT bandA =<< readIORef (gsDockApplied gsT)
  re2 <- dockAt gsT bandA =<< readIORef (gsDockApplied gsT)
  gateAssert "panels.float.toggle-reopened" (reopened == Just True)
  gateAssert ("panels.float.toggle-relaunch-forces: " ++ show re1) (re1 == always ++ body)
  gateAssert ("panels.float.toggle-relaunch-once: " ++ show re2) (re2 == body)
  -- (5) production: K2b holds a startup-open Panels (the gate has no engine, top 0), the first placed
  -- build puts the FirstUseEver pair right before its window, and a later window resize sends nothing.
  inventory <- newInventoryState
  gsK <- newGUIStateWith PanelSpec.defaultPanelState
  let ctx = landmarksGateContext inventory
      panelsWin = PanelSpec.panelWindowCommand "Panels"
      build c = renderAllPanels gsK c
      beforeWin cs = case break (== panelsWin) cs of
        (pre, _ : _) -> Just (reverse (take 2 (reverse pre)))
        _            -> Nothing
  held <- replicateM workTopDeferLimit (build ctx)
  gateAssert "panels.float.k2b-held-builds-draw-no-panels" (all (notElem panelsWin) held)
  heldMemo <- readIORef (gsDockApplied gsK)
  gateAssert "panels.float.k2b-held-memo-absent" (Map.notMember panelsChromeMemoKey heldMemo)
  placed <- build ctx
  gateAssert ("panels.float.k2b-placed-firstuse: " ++ show (beforeWin placed))
    (case beforeWin placed of
       Just [SetWindowPos _ _, SetWindowSize _ _] -> True
       _                                          -> False)
  gateAssert "panels.float.k2b-placed-once" (length (filter (== panelsWin) placed) == 1)
  -- Kept: the (up to) two commands before the window are the previous block's tail, never a placement.
  resized <- build ctx { pcWinWidth = 3840 }
  gateAssert ("panels.float.renderer-resize-keeps: " ++ show (beforeWin resized))
    (case beforeWin resized of
       Just pre -> not (any isPosOrSize pre)
       Nothing  -> False)
  gateAssert "panels.float.renderer-resize-window-drawn" (length (filter (== panelsWin) resized) == 1)
  -- G2b re-fit (LEG 2 nit 2, Envy 12-13): a placed column re-fits to a changed band ONLY while it still
  -- sits at the rect it was placed at. The renderer-resize "kept" above holds because the gate's engine
  -- stub reports no live rect (Nothing = not drawn), so nothing re-fits there.
  let memoR = (0, 98, 349, 980) :: (Int, Int, Int, Int)
      newR  = (0, 98, 349, 560) :: (Int, Int, Int, Int)   -- Chat docked under it: the band now stops higher
      at (x, y, w, h) = ((fromIntegral x, fromIntegral y, fromIntegral w, fromIntegral h), False)
      moved = ((180.0, 140.0, 349.0, 980.0), False)        -- the user dragged it
      resizedU = ((0.0, 98.0, 420.0, 980.0), False)        -- the user widened it
      docked = (fst (at memoR), True)
  gateAssert "panels.refit.pos-untouched-column-refits" (chromeRefit (Just memoR) (Just (at memoR)) newR)
  gateAssert "panels.refit.pos-within-2px" (chromeRefit (Just memoR) (Just ((0.4, 99.6, 348.0, 981.5), False)) newR)
  gateAssert "panels.refit.neg-moved-stays" (not (chromeRefit (Just memoR) (Just moved) newR))
  gateAssert "panels.refit.neg-resized-stays" (not (chromeRefit (Just memoR) (Just resizedU) newR))
  gateAssert "panels.refit.neg-docked-stays" (not (chromeRefit (Just memoR) (Just docked) newR))
  gateAssert "panels.refit.neg-same-band" (not (chromeRefit (Just memoR) (Just (at memoR)) memoR))
  gateAssert "panels.refit.neg-not-drawn" (not (chromeRefit (Just memoR) Nothing newR))
  gateAssert "panels.refit.neg-never-placed" (not (chromeRefit Nothing (Just (at memoR)) newR))
  putStrLn ("PANELS_FLOAT_KEEP_GATE PASS launch=" ++ show (take 2 launched)
    ++ " band-change=kept resize=kept relaunch=Always-once held=" ++ show workTopDeferLimit
    ++ " placed=firstuse-before-window renderer-resize=kept neg=master-rule-rejected(launch,band)"
    ++ " refit=untouched-only(pos 2, neg moved/resized/docked/same/undrawn/unplaced)")

-- WINDOW RECT (backlog d, lane-DEVFIX 2026-12-08; design paper r2 07013D2B, Envy's caption rule) ----------
-- chooseLaunchRect restores window_rect.txt only when the saved rect's top 30 px (the caption) lies inside
-- some monitor's WORK area for its full height and overlaps it by >= 100 px; else today's 80 % rule
-- (workFractionRect of the primary work area, the function createWindowWorkFraction uses), never maximized.
-- One monitor 1440x900 with work (0,0,1440,852) unless noted (BoxName's launch, inferred from dfxpp).
-- Three NEG choosers, each FAILS its case; the NEG harness with the production rule matches production.
-- G4 (lane-GUI 12-13; owner: "the search panel ... needs a horizontal resizable slider so the left side can
-- be made larger to show longer names"). The Search panel draws VSplitter 16270 BETWEEN its two panes; the
-- list fills all but the detail reserve (so the bar never leaves the window); a drag right widens the list;
-- both ends clamp. The People kit's KitBodyBegin carries splitter 16271 + its detail width, and its drag
-- (scale-1 px from the engine) moves and clamps the same way. PLANT: the old fixed 350 px list.
splittersSuite :: IO ()
splittersSuite = withFreshDirectory "splitters" $ \_ -> do
  gs <- newGUIStateWith (Map.insert "Search" True PanelSpec.defaultPanelState)
  cmds0 <- renderUnifiedSearch gs
  let listW cmds = [ w | BeginChild "##search_results" w _ _ <- cmds ]
      bars cmds = [ sid | VSplitter sid _ _ <- cmds ]
      tag c = case c of
        BeginChild "##search_results" _ _ _ -> ["list"]
        VSplitter _ _ _                     -> ["bar"]
        BeginChild "##search_detail" _ _ _  -> ["detail"]
        _                                   -> []
      order = concatMap tag cmds0 :: [String]
  gateAssert ("splitters.search.bar: " ++ show (bars cmds0)) (bars cmds0 == [searchSplitterId])
  gateAssert ("splitters.search.order: " ++ show order) (order == ["list", "bar", "detail"])
  gateAssert ("splitters.search.default-list: " ++ show (listW cmds0)) (listW cmds0 == [negate (320 + 22)])
  let plantFixed = [350 :: Float]
  putStrLn ("splitters.plant old fixed list width " ++ show plantFixed ++ " vs now " ++ show (listW cmds0))
  gateAssert "splitters.plant-old-list-was-fixed" (plantFixed /= listW cmds0)
  processUIEvents gs [SplitterDragged searchSplitterId 100]
  d1 <- readIORef (gsSearchDetailW gs)
  cmds1 <- renderUnifiedSearch gs
  gateAssert ("splitters.search.drag-right-widens-list: " ++ show (d1, listW cmds1))
    (d1 == 220 && listW cmds1 == [negate (220 + 22)])
  processUIEvents gs [SplitterDragged searchSplitterId 5000]
  dMin <- readIORef (gsSearchDetailW gs)
  processUIEvents gs [SplitterDragged searchSplitterId (-50000)]
  dMax <- readIORef (gsSearchDetailW gs)
  gateAssert ("splitters.search.clamped: " ++ show (dMin, dMax)) (dMin == 160 && dMax == 1200)
  let body = [ (sid, f1) | Kit KitBodyBegin sid _ f1 _ _ <- withPeopleSplitter 336
                 [Kit KitBodyBegin 0 "" 0 0 0, Kit KitListBegin 0 "" 0 0 0] ]
  gateAssert ("splitters.people.body: " ++ show body) (body == [(peopleSplitterId, 336)])
  processUIEvents gs [SplitterDragged peopleSplitterId 40]
  p1 <- readIORef (gsPeopleDetailW gs)
  gateAssert ("splitters.people.drag: " ++ show p1) (p1 == 296)
  gateAssert "splitters.people.clamp"
    (peopleDetailDrag 99999 336 == 200 && peopleDetailDrag (-99999) 336 == 1600 && peopleDetailDrag (0/0) 336 == 336)
  putStrLn "SPLITTERS_GATE PASS search=bar+order+reserve+drag+clamp people=body+drag+clamp plant=fixed350"

-- G2 / G2b / G2c (lane-GUI 2026-12-13). Owner: "the screen center needs to follow the center of vertical
-- *and* horizontal docked panels"; docking must work both ways; a semi-hideable bottom bar.
--   * the world rect and both lens shifts (Viewer.GUI.ViewRect): unknown node = no shift; X equals the
--     pre-G2 engine formula; a bottom dock moves the centre UP; wedge panels narrow the rect; the wedge
--     band is the world node's extent (G2b) with the old bar-to-bar fallback;
--   * ROUND TRIP over a grid of docked layouts: the render projection puts the view axis on the rect's
--     centre pixel, and the click ray (ObjectPicking's formula) of a pixel 1 % inside each screen edge is
--     inside the frustum planes (SceneCullFFI.extractFrustumPlanes) while 1 % outside is outside:
--     render, picking and culling agree on X AND Y. PLANT: the old X-only frustum (sy = 0) fails it;
--   * G2c: Hide (7061) collapses the bar to its "Show bar" tab (7062) and the tab brings it back.
viewRectSuite :: IO ()
viewRectSuite = withFreshDirectory "viewrect" $ \_ -> do
  let w = 1920 :: Float
      h = 1080 :: Float
      near a b = abs (a - b) < 1.0e-3
      shifts c l r = lensShiftsFor w h (viewRectFor w h (centralKnown c) l r)
  gateAssert "viewrect.unknown-central" (centralKnown (0, 0, 0, 0) == Nothing && shifts (0, 0, 0, 0) Nothing Nothing == (0, 0))
  gateAssert "viewrect.nan-central" (centralKnown (0 / 0, 0, 100, 100) == Nothing)
  let (sxL, _) = shifts (400, 100, 1520, 935) Nothing Nothing
  gateAssert ("viewrect.left-dock-x-equals-old-formula: " ++ show sxL) (near sxL (1 - (2 * 400 + 1520) / 1920))
  let (sxB, syB) = shifts (0, 100, 1920, 635) Nothing Nothing
  gateAssert ("viewrect.bottom-dock-moves-centre-up: " ++ show (sxB, syB))
    (near sxB 0 && syB > 0 && near syB (1 - (100 + 735) / 1080))
  let (wl, wr) = wedgeEdges [(True, (0, 100, 350, 467)), (True, (0, 567, 300, 468)), (False, (1500, 100, 420, 467))]
  gateAssert ("viewrect.wedge-edges: " ++ show (wl, wr)) (wl == Just 350 && wr == Just 1500)
  let vrW = viewRectFor w h (centralKnown (0, 100, 1920, 935)) wl wr
  gateAssert ("viewrect.wedge-rect: " ++ show vrW) (vrX0 vrW == 350 && vrX1 vrW == 1500 && vrY0 vrW == 100)
  gateAssert "viewrect.wedge-never-collapses"
    (viewRectFor w h (centralKnown (0, 100, 1920, 935)) (Just 1700) (Just 200) == ViewRect 0 100 1920 1035)
  gateAssert "viewrect.band-central (G2b)"
    (wedgeBand w (90, 1045) (centralKnown (400, 100, 1520, 635)) == ((400, 1920), (100, 735)))
  gateAssert "viewrect.band-fallback" (wedgeBand w (90, 1045) Nothing == ((0, 1920), (90, 1045)))
  -- Round trip. Camera at the origin looking down -z (view = identity); the pick ray of pixel (px, py)
  -- is fwd + cx*tanH*right + cy*tanV*up with cx = ndcX + sx, cy = (1 - 2py/h) - sy (ObjectPicking).
  let tanV = tan (radians 60 / 2)
      tanH = tanV * (w / h)
      rayPoint (LensShift sx sy) px py =
        let cx = (2 * px / w - 1) + sx
            cy = (1 - 2 * py / h) - sy
        in (20 * cx * tanH, 20 * cy * tanV, -20 :: Float)
      inside planes (x, y, z) = and [ a * x + b * y + c * z + d >= 0 | [a, b, c, d] <- chunks4 planes ]
      chunks4 xs = case splitAt 4 xs of
        (p, []) -> [p | length p == 4]
        (p, rest) -> p : chunks4 rest
      edgeCheck rayLs frustLs =
        let planes = extractFrustumPlanes (0, 0, 0) (0, 0, -10) (round w) (round h) frustLs
            ins = [ (0.01 * w, h / 2), (0.99 * w, h / 2), (w / 2, 0.01 * h), (w / 2, 0.99 * h) ]
            outs = [ (-0.01 * w, h / 2), (1.01 * w, h / 2), (w / 2, -0.01 * h), (w / 2, 1.01 * h) ]
        in all (inside planes . uncurry (rayPoint rayLs)) ins && not (any (inside planes . uncurry (rayPoint rayLs)) outs)
      axisPixel (LensShift sx sy) =
        let p = setProjLensShift (LensShift sx sy) (mat4Perspective (radians 60) (w / h) 0.1 1000)
            m i j = p !! (j * 4 + i)
            clip i = m i 0 * 0 + m i 1 * 0 + m i 2 * (-5) + m i 3 * 1
            cw = clip 3
        in (((clip 0 / cw) + 1) / 2 * w, ((clip 1 / cw) + 1) / 2 * h)
      layouts = [ (x0, y0, cw, ch) | x0 <- [0, 300], y0 <- [60, 120]
                                   , cw <- [w - x0, w - x0 - 400], ch <- [h - y0 - 40, h - y0 - 400] ]
  forM_ layouts $ \c@(x0, y0, cw, ch) -> do
    let (sx, sy) = shifts c Nothing Nothing
        ls = LensShift sx sy
        (ax, ay) = axisPixel ls
    gateAssert ("viewrect.roundtrip.axis-on-rect-centre " ++ show (c, ax, ay))
      (abs (ax - (x0 + cw / 2)) < 0.5 && abs (ay - (y0 + ch / 2)) < 0.5)
    gateAssert ("viewrect.roundtrip.ray-vs-frustum " ++ show c) (edgeCheck ls ls)
  let (psx, psy) = shifts (0, 100, 1920, 635) Nothing Nothing
      plantOk = edgeCheck (LensShift psx psy) (LensShift psx 0)
  putStrLn ("viewrect.plant old X-only frustum (sy = 0) vs the shifted ray: edges agree = " ++ show plantOk)
  gateAssert "viewrect.plant-x-only-frustum-disagrees" (not plantOk)
  -- G2c: the bottom bar's hide button and restore tab.
  inventory <- newInventoryState
  gs <- newGUIStateWith (Map.insert "Toolbar" True PanelSpec.defaultPanelState)
  let toolbarIds cmds = [ (bid, lbl) | ButtonToolbar bid lbl _ <- cmds, bid >= 7020, bid <= 7062 ]
      render = renderAllPanels gs (landmarksGateContext inventory)
  shown0 <- toolbarIds <$> render
  gateAssert ("viewrect.bar.hide-button: " ++ show shown0) ((7061, "Hide") `elem` shown0 && (7020, "Chat###tbchat") `elem` shown0)
  processUIEvents gs [ButtonClicked 7061]
  hidden <- toolbarIds <$> render
  gateAssert ("viewrect.bar.collapsed-to-tab: " ++ show hidden) (hidden == [(7062, "Show bar")])
  processUIEvents gs [ButtonClicked 7062]
  back <- toolbarIds <$> render
  gateAssert ("viewrect.bar.restored: " ++ show back) (back == shown0)
  -- LEG 2 nit (12-13): the tab's label line (its font x the toolbar's 1.30 window scale) fits the strip
  -- at every UI scale (the engine now caps the plate at the strip). PLANT: the old 14-px strip with an
  -- 11-px label overflowed at 1.5x (21 px strip, 21.45 px line) - the clipped "Show bar" on the leg.
  let tabFits h f s = 1.30 * f s + 2 <= h s
      scales = [1.0, 1.5, 2.0, 2.25, 3.0] :: [Float]
  gateAssert ("viewrect.bar.tab-fits: " ++ show [(s, toolbarTabHeight s, 1.30 * toolbarTabFont s) | s <- scales])
    (all (tabFits toolbarTabHeight toolbarTabFont) scales)
  let oldFits = tabFits (\s -> fromIntegral (ceiling (14 * s) :: Int)) (\s -> 11 * s) 1.5
  putStrLn ("viewrect.plant old 14-px tab with an 11-px label fits at 1.5x = " ++ show oldFits)
  gateAssert "viewrect.plant-old-tab-overflows" (not oldFits)
  putStrLn ("VIEWRECT_GATE PASS layouts=" ++ show (length layouts)
            ++ " roundtrip=axis+ray-vs-frustum(X,Y) plant=x-only-frustum-fails band=central+fallback bar=hide+tab+restore tab=fits(plant-old-overflows)")

-- [SUITE] lane-GUI 2026-12-13: the --suite menu's pure rules (Viewer.Suite.Menu) on lane-SUITE's own data,
-- test/fixtures/suite/suite_menu_r17.json = `git show 522f1822e:suite/suite_menu.json` byte for byte (13FE0CB1), except the
-- replay option's label, renamed later in the menu and here (it said "Same frame every run"; now "Stop at a fixed frame").
-- MENU_SPEC_r1 r1.17 rules 2d / 3 / 3b / 5 / 6 / 7 / 9 / 10 / 11 / 15 / 16 / 17a + GUI_ANSWERS_r0 (rule 21) Q2 / Q6.
-- Expected values are read from the fixture where they are words (never retyped here), counted where structure.
suiteMenuSuite :: FilePath -> IO ()
suiteMenuSuite root = do
  bytes <- BS.readFile (root </> "test" </> "fixtures" </> "suite" </> "suite_menu_r17.json")
  menu <- case SM.decodeMenu bytes of
    Left e -> throwIO (GateFailure ("suite.parse: " ++ T.unpack e))
    Right m -> pure m
  let rows = SM.menuRows menu
      rowOf i = maybe (throwIO (GateFailure ("suite.row-missing " ++ T.unpack i))) pure (SM.findRow menu i)
      allTrue = SM.Gates (Map.fromList [ (g, True) | r <- rows, g <- SM.rowGates r ]) Map.empty Nothing
      setGate g b gs = gs { SM.gGates = Map.insert g b (SM.gGates gs) }
      view = SM.rowView (SM.smDefaultGreyed menu)
  -- Parser: r17 = 18 rows in 5 sections, 4 hero cards, 3 theme options, one toggle, a start_here and a persona.
  gateAssert ("suite.parse.shape rows=" ++ show (length rows) ++ " sections=" ++ show (length (SM.smSections menu)))
    (length rows == 18 && length (SM.smSections menu) == 5 && length (SM.smHero menu) == 4
     && fmap (length . SM.tpOptions) (SM.smThemePicker menu) == Just 3
     && sum (map (length . SM.secToggles) (SM.smSections menu)) == 1
     && isJust (SM.smStartHere menu) && fmap (length . SM.psCaptionLines) (SM.smPersona menu) == Just 2)
  gateAssert "suite.parse.not-a-menu" (all (either (const True) (const False) . SM.decodeMenu) ["[]", "{}", "nope", "{\"title\":\"x\"}"])
  gateAssert "suite.parse.bom-and-wrong-type-field"
    (either (const False) ((== "") . SM.smHonestLine)
       (SM.decodeMenu (BS.pack [0xEF, 0xBB, 0xBF] <> "{\"title\":\"x\",\"honest_line\":5,\"sections\":[]}")))
  -- Rule 20: the dev-build rows carry their own button word.
  pinned <- rowOf "play_pinned"
  workspace <- rowOf "play_workspace"
  gateAssert "suite.rule20.button-word-from-data" (isJust (SM.rowButton pinned) && isJust (SM.rowButton workspace))
  -- Rule 3: no gates file = every row greyed; every gate true = every live-state row live with its action.
  gateAssert "suite.rule3.every-row-gated" (all (not . null . SM.rowGates) rows)
  -- (no gates file = claude_on_path false = the big button is live as its rule-2d installer, by design.)
  gateAssert "suite.rule3.no-gates-all-greyed"
    (map SM.rowId (filter (SM.rvLive . view SM.noGates) rows) == ["claude"]
     && all (SM.rvAlt . view SM.noGates) (filter (SM.rvLive . view SM.noGates) rows))
  gateAssert "suite.rule3.all-gates-all-live" (all (\r -> SM.rvLive (view allTrue r) && SM.rvAction (view allTrue r) == SM.rowAction r) rows)
  gateAssert "suite.rule3.state-not-live-greyed" (not (SM.rvLive (view allTrue pinned { SM.rowState = "soon" })))
  gateAssert "suite.rule3.no-action-greyed" (not (SM.rvLive (view allTrue pinned { SM.rowAction = Nothing })))
  -- Rule 2d: the big button is the installer when exactly claude_on_path is false; with a second false gate it greys.
  claude <- rowOf "claude"
  gf <- maybe (throwIO (GateFailure "suite.rule2d.no-when_gate_false")) pure (SM.rowWhenGateFalse claude)
  let alt = view (setGate "claude_on_path" False allTrue) claude
      claude2 = claude { SM.rowGates = SM.rowGates claude ++ ["mcp_ok"] }
      onlyClaudeFalse = setGate "claude_on_path" False (setGate "mcp_ok" True allTrue)
      twoFalseGates = setGate "mcp_ok" False onlyClaudeFalse
  gateAssert "suite.rule2d.alt-live" (SM.rvLive alt && SM.rvAlt alt && SM.rvLabel alt == SM.gfLabel gf && SM.rvAction alt == Just (SM.gfAction gf))
  gateAssert "suite.rule2d.alt-not-on-true" (not (SM.rvAlt (view allTrue claude)))
  gateAssert "suite.rule2d.two-gates-one-false-alt" (SM.rvAlt (view onlyClaudeFalse claude2))
  gateAssert "suite.rule2d.two-false-greyed" (not (SM.rvLive (view twoFalseGates claude2)))
  -- Rule 3b: Record's text by the FIRST false gate that has an entry; else greyed_text.
  record <- rowOf "record"
  let byGate = SM.rowGreyedByGate record
      recText gs = SM.rvLine (view gs record)
  gateAssert "suite.rule3b.platform-text"
    (Just (recText (setGate "record_supported" False (setGate "record_platform_ok" False allTrue))) == lookup "record_platform_ok" byGate)
  gateAssert "suite.rule3b.falls-back-to-greyed_text"
    (Just (recText (setGate "record_supported" False allTrue)) == SM.rowGreyedText record
     && Just (recText (setGate "runtime_ok" False allTrue)) == SM.rowGreyedText record)
  -- Rules 6 + 11: substitution, single pass.
  let env = SM.SubstEnv "C:\\S" Nothing (Just (10, 20, 1900, 1000)) (Just 300) (Map.fromList [("runtimeExe", "C:\\S\\runtime\\opengirl.exe")])
  gateAssert "suite.rule6.values"
    (mapM (SM.substitute env) ["${suiteRoot}/captures", "${workspaceRoot}", "${winRect}", "${reserveBottom}", "${runtimeExe}", "a${x"]
       == Right ["C:\\S/captures", "C:\\S\\opengirl", "10,20,1900,1000", "300", "C:\\S\\runtime\\opengirl.exe", "a${x"])
  gateAssert "suite.rule6.unknown-refuses" (SM.substitute env "${picked}" == Left "picked" && SM.substitute env "${nope}" == Left "nope"
                                            && SM.substitute env "${workspaceExe}" == Left "workspaceExe")
  gateAssert "suite.rule6.single-pass" (SM.substitute env { SM.sePicked = Just "${suiteRoot}" } "${picked}" == Right "${suiteRoot}")
  -- r18: gates.json paths.workspaceRoot wins when present and non-empty; else <suiteRoot>\opengirl.
  gateAssert "suite.rule6.workspaceRoot-from-gates"
    (SM.substitute env { SM.sePaths = Map.insert "workspaceRoot" "C:\\dev" (SM.sePaths env) } "${workspaceRoot}" == Right "C:\\dev"
     && SM.substitute env { SM.sePaths = Map.insert "workspaceRoot" "" (SM.sePaths env) } "${workspaceRoot}" == Right "C:\\S\\opengirl")
  -- Rule 5: argv list for a script under the root; refusals. PLANT: an extension-only check accepts the escapes.
  gateAssert "suite.rule5.argv"
    (SM.scriptArgv "C:\\S\\" "tools/play.ps1" ["-Which", "pinned"]
       == Right ["-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "C:\\S\\tools\\play.ps1", "-Which", "pinned"])
  let escapes = ["../x.ps1", "tools/../../x.ps1", "C:/x.ps1", "\\\\srv\\x.ps1", "/x.ps1", "tools/x.ps1:s.ps1", "tools/.../x.ps1", "tools./x.ps1", ""]
      refused s = either (const True) (const False) (SM.scriptArgv "C:\\S" s [])
      naiveAccepts s = T.toLower (T.takeEnd 4 s) == ".ps1"
  gateAssert ("suite.rule5.refusals") (all refused (escapes ++ ["tools/x.bat", "tools/x.ps1.bat"]))
  putStrLn ("suite.plant extension-only check accepts the escapes = " ++ show (filter naiveAccepts escapes))
  gateAssert "suite.rule5.plant-naive-accepts" (length (filter naiveAccepts escapes) >= 7)
  gateAssert "suite.rule5.every-data-script-ok"
    (all (\a -> not (refused (SM.acScript a))) ([ a | r <- rows, Just a <- [SM.rowAction r] ] ++ [SM.gfAction gf]))
  -- Rule 7 + 9: options append; exit meanings.
  replay <- rowOf "replay"
  ra <- maybe (throwIO (GateFailure "suite.rule7.replay-no-action")) pure (SM.rowAction replay)
  gateAssert "suite.rule7.options"
    (SM.optionArgs ra [] == SM.acArgs ra && SM.optionArgs ra [True] == SM.acArgs ra ++ concatMap SM.roArgs (SM.acOptions ra)
     && not (null (SM.acOptions ra)) && isJust (SM.acPick ra))
  gateAssert "suite.rule9.exit" (Just (SM.exitMeaning record 5) == lookup 5 (SM.rowExitCodes record) && SM.exitMeaning record 42 == "exit 42")
  -- Rules 15 + 16: settings keep unknown keys; defaults; theme ids.
  let s0 = SM.decodeSettings "{\"theme\":\"goth\",\"remote_control\":false,\"zz\":[1,2]}"
  toggle <- case [ t | s <- SM.smSections menu, t <- SM.secToggles s ] of
    (t : _) -> pure t
    [] -> throwIO (GateFailure "suite.rule15.no-toggle")
  let s1 = SM.decodeSettings (BL.toStrict (SM.encodeSettings (SM.settingsSetToggle (SM.tgId toggle) True s0)))
      picker = SM.smThemePicker menu
  gateAssert "suite.rule15.round-trip-keeps-unknown"
    (SM.settingsToggle s1 toggle && SM.settingsTheme picker s1 == "goth"
     && "\"zz\":[1,2]" `T.isInfixOf` TE.decodeUtf8 (BL.toStrict (SM.encodeSettings s1)))
  gateAssert "suite.rule15.defaults"
    (SM.settingsToggle (SM.decodeSettings "") toggle == SM.tgDefault toggle && SM.tgDefault toggle
     && not (SM.settingsToggle s0 toggle))
  gateAssert "suite.rule16.theme-defaults"
    (SM.settingsTheme picker (SM.decodeSettings "{\"theme\":\"neon\"}") == "pastel" && SM.settingsTheme picker (SM.decodeSettings "") == "pastel"
     && SM.settingsTheme Nothing s0 == "pastel")
  gateAssert "suite.rule16.engine-index"
    (map (SM.themeEngineIndex . SM.toId) (maybe [] SM.tpOptions picker) `elem` [ [0, 1, 2], [0, 2, 1] ]
     && SM.themeEngineIndex "cottage" == 1 && SM.themeEngineIndex "goth" == 2 && SM.themeEngineIndex "x" == 0)
  -- Rule 21 Q2: placement; the second button hides while greyed. NEG: no hero = every non-big row a tile.
  let placeOf m r = listToMaybe [ SM.rowPlacement m s r | s <- SM.smSections m, r' <- SM.secRows s, SM.rowId r' == SM.rowId r ]
      noHero = menu { SM.smHero = [] }
  gateAssert "suite.q2.placement"
    (map (placeOf menu) [record, pinned, claude, workspace] == map Just [SM.PlaceCard 0, SM.PlaceCard 3, SM.PlaceBig, SM.PlaceOnCard "play_pinned"]
     && length [ r | r <- rows, placeOf menu r == Just SM.PlaceTile ] == 12
     && map SM.rowId (SM.cardSecondRows menu "play_pinned") == ["play_workspace"])
  gateAssert "suite.q2.no-hero-tiles" (placeOf noHero workspace == Just SM.PlaceTile && placeOf noHero record == Just SM.PlaceTile)
  gateAssert "suite.q2.hide-when-greyed"
    (not (SM.rowShown (view (setGate "workspace_built" False allTrue) workspace)) && SM.rowShown (view allTrue workspace)
     && SM.rowShown (view SM.noGates record))
  -- Rule 17 (a): the presses row runs with -Command <command>; the installer when 2d holds; nothing when greyed.
  sh <- maybe (throwIO (GateFailure "suite.rule17.no-start_here")) pure (SM.smStartHere menu)
  let tailIs a = drop (length (SM.acArgs a) - 2) (SM.acArgs a) == ["-Command", SM.shCommand sh]
  gateAssert "suite.rule17.open" (maybe False (\(_, a) -> tailIs a && Just a { SM.acArgs = take (length (SM.acArgs a) - 2) (SM.acArgs a) } == SM.rowAction claude)
                                    (SM.startHereAction menu allTrue sh))
  gateAssert "suite.rule17.installer" (maybe False (\(_, a) -> tailIs a && SM.acScript a == SM.acScript (SM.gfAction gf))
                                         (SM.startHereAction menu (setGate "claude_on_path" False allTrue) sh))
  gateAssert "suite.rule17.greyed-nothing" (isNothing (SM.startHereAction menu SM.noGates sh { SM.shPresses = "record" })
                                            && isNothing (SM.startHereAction menu allTrue sh { SM.shPresses = "no-such-row" }))
  -- Rule 10 strip; rule 21 Q6 session file.
  gateAssert "suite.rule10.reserve"
    (map (uncurry SM.reserveBottomPx) [(Nothing, 1000), (Nothing, 600), (Just 500, 1000), (Just 5000, 1000)] == [300, 240, 500, 1000]
     && SM.reservedRect 1920 1000 300 == (0, 0, 1920, 700))
  gateAssert "suite.q6.session"
    (fmap SM.csPid (SM.decodeClaudeSession "{\"pid\":42,\"started_utc\":\"2026-12-13T21:00:00Z\",\"console_hwnd\":1,\"top_hwnd\":2,\"command\":\"\"}") == Just 42
     && isNothing (SM.decodeClaudeSession "{\"started_utc\":\"x\"}"))
  putStrLn ("SUITE_MENU_GATE PASS rows=" ++ show (length rows) ++ " sections=" ++ show (length (SM.smSections menu))
            ++ " rules=2d,3,3b,5,6,7,9,10,15,16,17a,20,21(Q2,Q6) plant=ext-only-script-check-accepts-escapes")
  suiteRenderChecks menu allTrue
  -- r18 (lane-SUITE chain 4): test/fixtures/suite/suite_menu_r18.json = `git show 6ba51afae:suite/suite_menu.json`
  -- byte for byte, except the replay option's label (renamed, as in r17's note). It parses, passes the same render
  -- checks, and (leg 5 B4) on Windows gates, where start.ps1
  -- sets record_platform_ok = not Wine and record_supported = the pin's feature, Record shows the row's own
  -- greyed_text, never the Linux line.
  bytes18 <- BS.readFile (root </> "test" </> "fixtures" </> "suite" </> "suite_menu_r18.json")
  menu18 <- case SM.decodeMenu bytes18 of
    Left e -> throwIO (GateFailure ("suite.r18.parse: " ++ T.unpack e))
    Right m -> pure m
  record18 <- maybe (throwIO (GateFailure "suite.r18.row-missing record")) pure (SM.findRow menu18 "record")
  let allTrue18 = SM.Gates (Map.fromList [ (g, True) | r <- SM.menuRows menu18, g <- SM.rowGates r ]) Map.empty Nothing
      windowsNoFeature = setGate "record_supported" False (setGate "record_platform_ok" True allTrue18)
      rec18 gs = SM.rvLine (SM.rowView (SM.smDefaultGreyed menu18) gs record18)
  gateAssert "suite.b4.windows-record-text-is-greyed_text"
    (Just (rec18 windowsNoFeature) == SM.rowGreyedText record18
     && Just (rec18 windowsNoFeature) /= lookup "record_platform_ok" (SM.rowGreyedByGate record18))
  gateAssert "suite.b4.neg-leg5-gates-give-the-platform-line"
    (Just (rec18 (setGate "record_supported" True (setGate "record_platform_ok" False allTrue18)))
       == lookup "record_platform_ok" (SM.rowGreyedByGate record18))
  putStrLn ("SUITE_MENU_GATE r18 rows=" ++ show (length (SM.menuRows menu18)))
  suiteRenderChecks menu18 allTrue18

-- | [SUITE] Viewer.Suite.Render on the r17 fixture: rule 18 (never drops a row, scrolls instead; the design size
-- does not scroll), rule 3 on screen (a greyed row is drawn flat), the frame's pushes balance, every Kit text
-- crosses the wire whole (head + CONT), every drawn id decodes back. NEGs: a layout missing its last tile and a
-- frame with every flag cleared are both caught.
suiteRenderChecks :: SM.SuiteMenu -> SM.Gates -> IO ()
suiteRenderChecks menu allTrue = do
  let st m g w h = SR.SuiteState m g (SM.decodeSettings "") w h
                     (fromIntegral (SM.reserveBottomPx Nothing (round h))) 1 0 Map.empty Map.empty Nothing False Nothing Nothing
      dg = SM.smDefaultGreyed menu
      shownIds g = [ SM.rowId r | r <- SM.menuRows menu, SM.rowShown (SM.rowView dg g r) ]
      placedIds l = map fst (SR.slBigs l) ++ map fst (SR.slCards l) ++ [ i | SR.ColTile i _ <- SR.slColumns l ]
                    ++ [ SM.rowId r | (c, _) <- SR.slCards l, r <- SM.cardSecondRows menu c ]
      dropped g l = filter (`notElem` placedIds l) (shownIds g)
      rectsOf l = map snd (SR.slBigs l ++ SR.slCards l ++ SR.slLeftSwitch l) ++ [ r | SR.ColTile _ r <- SR.slColumns l ]
      sizes = [(1920, 1080), (1280, 720), (1024, 640), (900, 600), (2560, 1400)] :: [(Float, Float)]
      cases = [ (w, h, g) | (w, h) <- sizes, g <- [allTrue, SM.noGates] ]
      isKit k c = case c of
        Kit op _ _ _ _ _ -> op == k
        _ -> False
      isBeginChild c = case c of
        BeginChild {} -> True
        _ -> False
      isPushFont c = case c of
        PushFont {} -> True
        _ -> False
      count p = length . filter p
      liveOf g rid = maybe False (SM.rvLive . SM.rowView dg g) (SM.findRow menu rid)
      rowButtons cmds = [ (rid, flags) | Kit op i _ _ _ flags <- cmds, op `elem` [KitSuiteButton, KitSuiteTile]
                                       , Just (SR.HitRow rid) <- [SR.hitFromId menu i] ]
      greyedBit f = odd ((round f :: Int) `div` 16)
      flatIffGreyed g bs = not (null bs) && all (\(rid, f) -> greyedBit f == not (liveOf g rid)) bs
  forM_ cases $ \(w, h, g) -> do
    let l = SR.suiteLayout (st menu g w h)
    gateAssert ("suite.rule18.nothing-dropped " ++ show (w, h) ++ " " ++ show (dropped g l)) (null (dropped g l))
    gateAssert ("suite.rule18.inside-width " ++ show (w, h)) (all (\(SR.Rect x _ rw _) -> x >= 0 && x + rw <= w + 0.5) (rectsOf l))
  let small = SR.suiteLayout (st menu allTrue 1280 720)
      design = SR.suiteLayout (st menu allTrue 1920 1080)
  gateAssert "suite.rule18.neg-drop-caught"
    (not (null (dropped allTrue small { SR.slColumns = take (length (SR.slColumns small) - 1) (SR.slColumns small) })))
  gateAssert ("suite.rule18.design-size-no-scroll contentH=" ++ show (SR.slContentH design) ++ " bodyH=" ++ show (SR.slBodyH design))
    (SR.slContentH design <= SR.slBodyH design + 0.5)
  gateAssert "suite.rule18.small-scrolls" (SR.slContentH small > SR.slBodyH small)
  -- Leg 5 B3 + B6 (Envy 12-13): the big buttons sit above the fold at any window >= 720 high (client 660 at
  -- 100 / 125 / 150 %); maximised 1080p @125 % (client 1920x991) and the design size fit the whole left column;
  -- the caption is whole above the bigs or not drawn. NEGs: the pre-fix placement (persona fixed at 336 with
  -- its caption) and a caption forced on at 720 are both caught.
  let stD w h d = (st menu allTrue w h) { SR.ssDpi = d }
      capN = maybe 0 (length . SM.psCaptionLines) (SM.smPersona menu)
      inBody l (_, SR.Rect _ y _ rh) = y + rh <= SR.slBodyH l + 0.5
      bigsAbove l = not (null (SR.slBigs l)) && all (inBody l) (SR.slBigs l)
      leftWhole l = bigsAbove l && all (inBody l) (SR.slLeftSwitch l)
      capWhole l = let capBottom = SR.slCaptionY l + fromIntegral capN * 19 * SR.slScale l
                   in not (SR.slCaption l)
                      || (capBottom <= SR.slBodyH l + 0.5 && all (\(_, SR.Rect _ y _ _) -> capBottom <= y + 0.5) (SR.slBigs l))
      prefix l = let SR.Rect _ _ pw _ = SR.slPersona l
                     sc = SR.slScale l
                     capB = if SR.slCaption l then 0 else 12 * sc + fromIntegral capN * 19 * sc
                     back = map (\(i, SR.Rect x y rw rh) -> (i, SR.Rect x (y + 336 * sc - pw + capB) rw rh))
                 in l { SR.slBigs = back (SR.slBigs l), SR.slLeftSwitch = back (SR.slLeftSwitch l) }
      fold720 = [ (1280, 660, 1), (1280, 660, 1.25), (1280, 660, 1.5), (1024, 660, 1.25), (1366, 690, 1) ] :: [(Float, Float, Float)]
      wholeLeft = [ (1920, 991, 1.25), (1920, 1080, 1), (1920, 1040, 1) ] :: [(Float, Float, Float)]
      pSizeOf l = let SR.Rect _ _ pw _ = SR.slPersona l in round pw :: Int
  forM_ (fold720 ++ wholeLeft) $ \(w, h, d) -> do
    let l = SR.suiteLayout (stD w h d)
    gateAssert ("suite.b3.big-above-fold " ++ show (w, h, d) ++ " persona=" ++ show (pSizeOf l) ++ " caption=" ++ show (SR.slCaption l))
      (bigsAbove l)
    gateAssert ("suite.b6.caption-whole-or-none " ++ show (w, h, d)) (capWhole l)
  forM_ wholeLeft $ \(w, h, d) ->
    gateAssert ("suite.b3.left-column-whole " ++ show (w, h, d)) (leftWhole (SR.suiteLayout (stD w h d)))
  let l720 = SR.suiteLayout (stD 1280 660 1.25)
      lMax = SR.suiteLayout (stD 1920 991 1.25)
  gateAssert "suite.b3.neg-prefix-720-caught" (not (bigsAbove (prefix l720)))
  gateAssert "suite.b3.neg-prefix-max-caught" (not (leftWhole (prefix lMax)))
  gateAssert "suite.b6.neg-forced-caption-caught" (not (capWhole l720 { SR.slCaption = True }))
  gateAssert ("suite.b3.design-persona-full " ++ show (pSizeOf design)) (pSizeOf design == 336)
  forM_ cases $ \(w, h, g) -> do
    let cmds = SR.renderSuite (st menu g w h)
        raws = cmdsToRaws cmds
        joinKit (r : rs) | crType r == 58 = let (cs, rest) = span ((== 59) . crType) rs in BS.concat (crText r : map crText cs) : joinKit rest
                         | otherwise = joinKit rs
        joinKit [] = []
        drawnIds = [ i | Kit op i _ _ _ _ <- cmds, op `elem` [KitSuiteButton, KitSuiteTile, KitSuiteSwitch, KitSuiteThemePicker] ]
    gateAssert ("suite.render.balanced " ++ show (w, h))
      (count isBeginChild cmds == count (== EndChild) cmds && count isPushFont cmds == count (== PopFont) cmds
       && count (isKit KitSuiteInk) cmds == count (isKit KitSuiteInkPop) cmds
       && count (isKit KitSuiteBegin) cmds == 1 && count (isKit KitSuiteEnd) cmds == 1)
    gateAssert ("suite.render.kit-text-whole " ++ show (w, h))
      (joinKit raws == [ TE.encodeUtf8 t | Kit _ _ t _ _ _ <- cmds ] && all ((<= 127) . BS.length . crText) raws)
    gateAssert ("suite.render.ids-decode " ++ show (w, h)) (all (isJust . SR.hitFromId menu) drawnIds)
    gateAssert ("suite.rule3.render-flat-iff-greyed " ++ show (w, h)) (flatIffGreyed g (rowButtons cmds))
  let greyFrame = SR.renderSuite (st menu SM.noGates 1920 1080)
  gateAssert "suite.rule3.neg-cleared-flags-caught" (not (flatIffGreyed SM.noGates [ (rid, 0) | (rid, _) <- rowButtons greyFrame ]))
  -- Ids: every hit round-trips; foreign ids do not decode.
  let hits = [ SR.HitRow (SM.rowId r) | r <- SM.menuRows menu ]
             ++ [ SR.HitToggle (SM.tgId t) | s <- SM.smSections menu, t <- SM.secToggles s ]
             ++ [ SR.HitTheme (SM.toId o) | Just tp <- [SM.smThemePicker menu], o <- SM.tpOptions tp ]
             ++ [ SR.HitStartHere, SR.HitRefresh, SR.HitOption "replay" 0, SR.HitShowFolder "record" ]
  gateAssert "suite.render.hit-round-trip" (all (\x -> (SR.hitId menu x >>= SR.hitFromId menu) == Just x) hits
                                            && isNothing (SR.hitFromId menu 0) && isNothing (SR.hitFromId menu 7012))
  -- Rule 21 Q1: caption bold marks; no persona = the frame only, no PERSONA caption. Since 6065c10bb the top bar's
  -- two-tone title (Render.suiteName: pre <> boldMark <> "Suite") is a KitSuiteCaption too: Q1 drops exactly ONE
  -- caption with exactly that text for smTitle, nothing looser (a second title, or any other caption, still fails).
  -- NEG: a real persona caption (from the with-persona frame) injected into the no-persona frame is caught.
  let noPersona = SR.renderSuite (st menu { SM.smPersona = Nothing } allTrue 1920 1080)
      withPersona = SR.renderSuite (st menu allTrue 1920 1080)
      titleCap ttl = case T.stripSuffix "Suite" ttl of
        Just pfx | not (T.null (T.strip pfx)) -> Just (pfx <> T.singleton SR.boldMark <> "Suite")
        _ -> Nothing
      menuTitleCap = titleCap (SM.smTitle menu)
      captionTexts cmds = [ x | Kit KitSuiteCaption _ x _ _ _ <- cmds ]
      dropOnce y (z : zs) = if z == y then zs else z : dropOnce y zs
      dropOnce _ [] = []
      personaCaps cmds = maybe id dropOnce menuTitleCap (captionTexts cmds)
      q1FrameOnly cmds = null (personaCaps cmds) && count (isKit KitSuitePersona) cmds == 1
      injected = take 1 [ c | c@(Kit KitSuiteCaption _ x _ _ _) <- withPersona, Just x /= menuTitleCap ]
  gateAssert "suite.q1.caption-bold"
    (SR.captionMarked ["Claude"] "with Claude as your pair programmer." == "with \x1e\&Claude\x1e as your pair programmer."
     && SR.captionMarked ["Claude"] "Claudes and claude." == "Claudes and claude.")
  gateAssert "suite.q1.no-persona-frame-only" (q1FrameOnly noPersona)
  gateAssert "suite.q1.neg-injected-persona-caption-caught"
    (length injected == 1 && not (q1FrameOnly (noPersona ++ injected)))
  -- Two-tone header (Yeuph 12-14): with the persona and without, exactly ONE title caption (a caption ending in
  -- "Suite") and it splits at the bold mark into "Open" + "Suite". Run on the shipped title: the r17/r18 fixtures
  -- are byte-for-byte copies from before the rename and say "BabySuite".
  let openMenu = menu { SM.smTitle = "OpenSuite" }
      titleCaps cmds = [ x | x <- captionTexts cmds, "Suite" `T.isSuffixOf` x ]
  forM_ [("persona", openMenu), ("no-persona", openMenu { SM.smPersona = Nothing })] $ \(nm, m') ->
    gateAssert ("suite.header.two-tone " ++ nm)
      (map (T.splitOn (T.singleton SR.boldMark)) (titleCaps (SR.renderSuite (st m' allTrue 1920 1080))) == [["Open", "Suite"]])
  -- Rule 16: the picker shows the remembered theme.
  gateAssert "suite.rule16.picker-index"
    (SR.pickerIndex menu (SM.decodeSettings "{\"theme\":\"goth\"}")
       == maybe 0 (\tp -> length (takeWhile ((/= "goth") . SM.toId) (SM.tpOptions tp))) (SM.smThemePicker menu)
     && SR.pickerIndex menu (SM.decodeSettings "") == 0)
  putStrLn ("SUITE_RENDER_GATE PASS sizes=" ++ show (length sizes) ++ " design contentH=" ++ show (round (SR.slContentH design) :: Int)
            ++ "/" ++ show (round (SR.slBodyH design) :: Int) ++ " 1280x720 contentH=" ++ show (round (SR.slContentH small) :: Int)
            ++ "/" ++ show (round (SR.slBodyH small) :: Int) ++ " hits=" ++ show (length hits)
            ++ " negs=drop-last-tile,cleared-flags,injected-persona-caption")

windowRectSuite :: IO ()
windowRectSuite = do
  let work1 = (0, 0, 1440, 852) :: (Int32, Int32, Int32, Int32)
      mon1 = (0, 0, 1440, 900) :: (Int32, Int32, Int32, Int32)
      work2 = (-1920, 0, 1920, 1040) :: (Int32, Int32, Int32, Int32)
      fallback80 = (144, 85, 1152, 681) :: (Int32, Int32, Int32, Int32)
      fileOf :: (Int32, Int32, Int32, Int32) -> Bool -> Maybe String
      fileOf (x, y, w, h) m = Just (unwords (map show [x, y, w, h]) ++ (if m then " 1" else " 0"))
      restoredAs r m lr = lr == LaunchRect r m LaunchSaved
      fellBack src lr = lr == LaunchRect fallback80 False src
      -- NEG harness: the production shape with a swappable restore test.
      negChooser :: ((Int32, Int32, Int32, Int32) -> SavedWindowRect -> Bool)
                 -> [(Int32, Int32, Int32, Int32)] -> Maybe String -> LaunchRect
      negChooser ok works file = case file of
        Nothing -> LaunchRect fallback80 False LaunchFallbackNoFile
        Just s -> case parseWindowRect s of
          Nothing -> LaunchRect fallback80 False LaunchFallbackBadFile
          Just r
            | any (`ok` r) works -> LaunchRect (swrX r, swrY r, swrW r, swrH r) (swrMaximized r) LaunchSaved
            | otherwise          -> LaunchRect fallback80 False LaunchFallbackOffMonitor
      noMissCheck _ _ = True
      positiveArea (wl, wt, ww, wh) r =
        min (wl + ww) (swrX r + swrW r) > max wl (swrX r)
          && min (wt + wh) (swrY r + swrH r) > max wt (swrY r)
      c5  = (-30000, -30000, 1360, 820)
      c6  = (0, 855, 400, 300)
      c11 = (100, -20, 1200, 800)
      cases =   -- (label, work areas, file, expected)
        [ ("4-saved-max",            [work1],        fileOf (40, 20, 1360, 820) True,   restoredAs (40, 20, 1360, 820) True)
        , ("5-offmonitor",           [work1],        fileOf c5 True,                    fellBack LaunchFallbackOffMonitor)
        , ("6-caption-on-taskbar",   [work1],        fileOf c6 False,                   fellBack LaunchFallbackOffMonitor)
        , ("7-edge-adjacent",        [work1],        fileOf (1440, 0, 400, 300) False,  fellBack LaunchFallbackOffMonitor)
        , ("8-partial",              [work1],        fileOf (1300, 700, 1360, 820) False, restoredAs (1300, 700, 1360, 820) False)
        , ("9-second-monitor",       [work1, work2], fileOf (-1800, 100, 1200, 800) False, restoredAs (-1800, 100, 1200, 800) False)
        , ("10-nofile",              [work1],        Nothing,                           fellBack LaunchFallbackNoFile)
        , ("11-caption-above-y0",    [work1],        fileOf c11 False,                  fellBack LaunchFallbackOffMonitor)
        , ("12-wider-than-monitor",  [work1],        fileOf (-200, 10, 2000, 800) False, restoredAs (-200, 10, 2000, 800) False)
        , ("13-overlap-100",         [work1],        fileOf (1340, 10, 400, 300) False, restoredAs (1340, 10, 400, 300) False)
        , ("13-overlap-99",          [work1],        fileOf (1341, 10, 400, 300) False, fellBack LaunchFallbackOffMonitor)
        , ("no-monitors-enumerated", [],             fileOf (40, 20, 1360, 820) False,  fellBack LaunchFallbackOffMonitor)
        ]
  -- 1. the fallback IS today's 80 % rule
  gateAssert ("window.rect.80pct: " ++ show (workFractionRect work1)) (workFractionRect work1 == fallback80)
  -- 2. parse / render round trip
  let samples = [ SavedWindowRect 40 20 1360 820 False, SavedWindowRect 40 20 1360 820 True
                , SavedWindowRect (-1800) (-60) 1200 800 False ]
  forM_ samples $ \r ->
    gateAssert ("window.rect.roundtrip: " ++ show r) (parseWindowRect (renderWindowRect r) == Just r)
  -- 3. bad files parse to Nothing and fall back
  let bad = ["", "Windowed", "1 2 3", "a b c d e", "0 0 50 50 0", "0 0 1360 820 2"] :: [String]
  forM_ bad $ \s -> do
    gateAssert ("window.rect.bad-parses: " ++ show s) (isNothing (parseWindowRect s))
    gateAssert ("window.rect.bad-falls-back: " ++ show s)
      (fellBack LaunchFallbackBadFile (chooseLaunchRect [work1] work1 (Just s)))
  -- 4..13 (+ no monitors): production, and the NEG harness with the production rule agrees on every case
  forM_ cases $ \(label, works, file, expect) -> do
    let got = chooseLaunchRect works work1 file
    gateAssert ("window.rect." ++ label ++ ": " ++ show got) (expect got)
    gateAssert ("window.rect.harness-matches-production " ++ label)
      (negChooser captionOnWorkArea works file == got)
  -- NEGs: each must FAIL its case
  gateAssert "window.rect.neg-no-miss-check-fails-5"
    (not (fellBack LaunchFallbackOffMonitor (negChooser noMissCheck [work1] (fileOf c5 True))))
  gateAssert "window.rect.neg-monitor-rect-fails-6"
    (not (fellBack LaunchFallbackOffMonitor (negChooser captionOnWorkArea [mon1] (fileOf c6 False))))
  gateAssert "window.rect.neg-positive-area-fails-11"
    (not (fellBack LaunchFallbackOffMonitor (negChooser positiveArea [work1] (fileOf c11 False))))
  putStrLn ("WINDOW_RECT_GATE PASS fallback=144,85,1152x681 roundtrip=" ++ show (length samples)
    ++ " bad=" ++ show (length bad) ++ " cases=" ++ show (length cases)
    ++ " caption=30px>=100px harness=matches-production"
    ++ " neg=no-miss-check(5),monitor-rect(6),positive-area(11) all-FAIL")

panelSuite :: FilePath -> IO ()
panelSuite root = do
  gateAssert "PanelSpec validation" (null PanelSpec.validatePanelSpecs)
  -- 2026-09-13: 44 -> 47 = Camera (2046, 431a3fb2), Avatars (2047, b68fe40d), CollisionCamera (2048, 77c5ba0b).
  -- The assert was already stale on master 690f4c15 (45 specs); the Gate suite has no hook running it.
  -- 2026-09-13 (Ellie providers): 47 -> 48 = EllieControls (2049), the Esc-menu
  -- provider selector. Non-dockable, so the dockable count is unchanged.
  -- 2026-09-14 (Advanced Graphics): +1 everywhere except the dockable count --
  -- AdvancedGraphics (2050) is another non-dockable Graphics-tab utility window.
  -- 2026-10-28 (gate-green item 3): RE-COUNTED by hand from PanelSpec.panelSpecs at f70ed8855
  -- (the gate could not link from ~10-19, so these asserts went unseen; the code is right and
  -- the expectations were old -- every surface below was added on purpose, each with its own
  -- toggle id and window, see the PanelSpec comments):
  --   toggles 50 = the 49 `window` specs (each carries a toggle id) + ChatOverlay (Overlay,
  --     toggle 2035) = the original 43 + Ellie (2061) + GameMenu (2029, 09-12) + Camera (2046)
  --     + Avatars (2047) + CollisionCamera (2048) + EllieControls (2049) + AdvancedGraphics
  --     (2050).  The old 49 left GameMenu out.
  --   windows 49 = the `window` specs: 37 dockable + 9 utilityNoDock (DockManager, Emoji,
  --     QuickActions, GameMenu, Camera, Avatars, CollisionCamera, EllieControls,
  --     AdvancedGraphics) + 2 panelSubmitNoDock (RLV, AvatarEditor) + 1 uploadNoDock.  Was 45.
  --   dockable 37: 38 until 2026-12-22, when MeshUpload became the window "Upload a model"
  --     (lane-UPLOAD). Its two columns do not fit a corner slot.
  gateAssert ("migration toggle count (actual " ++ show (length PanelSpec.togglePanelSpecs) ++ ", expected 50)") (length PanelSpec.togglePanelSpecs == 50)
  gateAssert ("window count (actual " ++ show (length PanelSpec.windowPanelSpecs) ++ ", expected 49)") (length PanelSpec.windowPanelSpecs == 49)
  gateAssert ("dockable renderer count (actual " ++ show (length PanelSpec.dockablePanelSpecs) ++ ", expected 37)") (length PanelSpec.dockablePanelSpecs == 37)
  -- 2026-09-19 (dC, R93b): THE OPCODE-56 PAYLOAD MUST NAME THE REAL IMGUI WINDOW.
  -- ImGui resolves window names by EXACT match ('ImGui::DockBuilderDockWindow' and
  -- 'ImGui::SetWindowPos' both look the window up by name), so a float request carrying
  -- the canonical panel name ("Friends") can never find the window that same panel opens
  -- ("Friends##hs") -- the whole handler silently does nothing, which is exactly why the
  -- c3d5b676 undock route changed nothing on screen.  This ties the float payload to the
  -- title 'panelWindowCommand' actually opens the window with, for every dockable panel,
  -- so the two cannot drift apart again.
  forM_ PanelSpec.dockablePanelSpecs $ \spec -> do
    let name = PanelSpec.canonicalName spec
        opened = case PanelSpec.panelWindowCommand name of
                   BeginWindow t -> Just t
                   BeginWindowClose _ t -> Just t
                   _ -> Nothing
        payload = panelFloatWindowName name
    gateAssert ("float payload names the window opened for " ++ show name)
      (opened == Just payload)
  -- 2026-09-20 (dC, R95a): A SLOT'S WIDTH BELONGS TO ITS CURRENT OCCUPANT.
  -- 'dlSlotWidths' was written only when a slot was EMPTY, so a wide panel docking
  -- into a slot that once held a narrow one inherited the narrow width — WorldMap
  -- (700px) into a slot remembered at 350px rendered at exactly HALF its intended
  -- width, and kept it across layout saves.  That is the owner's gate report on the
  -- R93c dock fix ("on dock the panel starts at half the width I want"; cf. his 09-15
  -- "panels need to be 2x the size").  Dock narrow-then-wide into ONE slot through the
  -- real dockPanel path and assert the slot ends at the wide panel's own width.
  dockSlotWidthSuite
  -- 2026-10-28 (gate-green item 3, same hand count): state keys 54 = 49 windows + 5 Chrome
  -- (StatsBar, MenuBar, Panels, Toolbar, Stats); was 50.  Manifest 83 = 49 windows +
  -- ChatOverlay + 4 launch chrome + 21 `transient` + 7 `transientOwned` + Stats; was 79.
  -- 2026-11-04 (gate G1): manifest 84 = + BroadcastBadge (`transient` Overlay "##dj_live", the
  -- On Air badge that emitted its window outside PanelSpec).  A transient adds no state key.
  -- 2026-11-22 [CAMGUIDE]: manifest 85 = + CameraGuide (`transient` Modal, the first-launch camera guide).
  -- 2026-12-05 [LSL 1+2]: manifest 86 = + LoadURL (`transient` Modal, llLoadURL offer).
  -- 2026-12-05 [M31-CRASHCONSENT]: manifest 87 = + CrashConsent (`transient` Modal "Crash reports", the
  -- crash-report consent window that emitted its window outside PanelSpec since CRASHBUNDLE 12-03).
  gateAssert ("persisted state-key count (actual " ++ show (length PanelSpec.panelStateNames) ++ ", expected 54)") (length PanelSpec.panelStateNames == 54)
  -- 2026-12-09 [TPV-FIX2 item 4]: manifest 88 = + FirstRunConsent (`transient` Modal "Before you start", the
  -- first-run updates + RLV questions card).
  -- 2026-12-13 [MAP-DESTINATION]: manifest 89 = + ScriptTeleport (`transient` Modal "Map destination", a script's
  -- llMapDestination offer, ScriptTeleportRequest Low 195).
  -- 2026-12-18 [LIB]: manifest 90 = + InventoryLibraryContext (`transient` Overlay "Library item", the
  -- Library item menu of Library v1).
  -- 2026-12-14 [CAPTURE]: manifest 91 = + RecBadge (`transient` Overlay "####rec_badge", the REC
  -- badge shown while a network capture is written). A transient adds no state key.
  -- 2026-12-22 [PAY / JOIN]: manifest 93 = + GroupJoin (`transient` Modal "Join group", the fee question before a
  -- group is joined) and + DebitAsk (`transient` Modal "Take L$ from your account?", the second question before a
  -- script may take L$).
  gateAssert ("manifest union count (actual " ++ show (length PanelSpec.panelSpecs) ++ ", expected 93)") (length PanelSpec.panelSpecs == 93)
  gateAssert "manifest default/state-key drift"
    (Map.keysSet PanelSpec.defaultPanelState == Set.fromList PanelSpec.panelStateNames)
  gateAssert ("original 43 plus later toggles inventory drift -- missing="
    ++ show [n | n <- PanelSpec.togglePanelNames, n `notElem` currentToggleNames]
    ++ " extra=" ++ show [n | n <- currentToggleNames, n `notElem` PanelSpec.togglePanelNames])
    (PanelSpec.togglePanelNames == currentToggleNames)
  withFreshDirectory "panel-state-authority" $ \_ -> do
    BSC.writeFile "gui_state.unknown.txt" "Console=True\nUnclassified=True\n"
    loaded <- loadPanelState "gui_state.unknown.txt"
    gateAssert "known persisted state key was not loaded"
      (Map.lookup "Console" loaded == Just True)
    gateAssert "unclassified persisted state key was retained"
      (Map.notMember "Unclassified" loaded)
  assertStaticPanelAuthority root
  dockCornerDropSuite
  printPanelDrift
  forM_ PanelSpec.panelSpecs runPanelLifecycle
  environmentRangeNegativeControl
  putStrLn $ "PANEL_COVERAGE manifest=" ++ show (length PanelSpec.panelSpecs)
    ++ " windows=" ++ show (length PanelSpec.windowPanelSpecs)
    ++ " dockable=" ++ show (length PanelSpec.dockablePanelSpecs)
    ++ " explicit_nonwindow=" ++ show (length PanelSpec.panelSpecs - length PanelSpec.windowPanelSpecs)
    ++ " equal=" ++ show
      (length PanelSpec.panelSpecs == length PanelSpec.windowPanelSpecs
        + (length PanelSpec.panelSpecs - length PanelSpec.windowPanelSpecs))

-- QUARTER-DOCK DRAG (2026-09-14) ---------------------------------------------
--
-- Dropping a dragged panel on one of the engine's four gold corner wedges emits
-- EVT_PANEL_DROPPED_ON_CORNER carrying the panel's WINDOW ID and a wire slot.
-- Three things have to hold, and each has a way of silently rotting:
--
--   1. the wire slot decodes to the DockSlot the engine drew (both sides of the
--      wire must agree on 0=TL 1=BL 2=TR 3=BR — nothing else checks this);
--   2. the window id routes back to the panel that declared it;
--   3. the resulting slot is a QUADRANT of the live band — half its height, one
--      side of it — not the full-height edge rail the owner lost to b5c8ae1f.
--
-- The drop is driven through 'processUIEvents', i.e. exactly the path the engine
-- event takes at runtime, so a broken handler fails here and not in the viewer.
dockCornerDropSuite :: IO ()
dockCornerDropSuite = do
  -- 1. the wire enum, both directions.
  gateAssert "dock.corner.wire.decode"
    (map dockSlotFromWire [0, 1, 2, 3]
      == [Just DockTL, Just DockBL, Just DockTR, Just DockBR])
  gateAssert "dock.corner.wire.rejects-out-of-range"
    (map dockSlotFromWire [-1, 4, 99] == [Nothing, Nothing, Nothing])
  gateAssert "dock.corner.wire.roundtrip"
    (all (\s -> dockSlotFromWire (dockSlotToWire s) == Just s) allSlots)

  -- 2. every DOCKABLE panel must carry a non-zero window id, because that id is
  -- the only thing the drop event can name it by. A dockable panel declared as
  -- a PlainWindow (id 0) would get no corner wedges at all and the loss would be
  -- silent — so it is a gate failure, not a runtime surprise.
  forM_ PanelSpec.dockablePanelSpecs $ \spec -> do
    let nm = T.unpack (PanelSpec.canonicalName spec)
    case PanelSpec.expectedCloseId spec of
      Just wid | wid /= 0 -> gateAssert ("dock.corner.id.routes." ++ nm)
        (panelNameFromToggleId wid == Just (PanelSpec.canonicalName spec))
      _ -> gateAssert ("dock.corner.id.dockable-has-window-id." ++ nm) False

  -- 3. the drop event itself, through the real dispatcher, for all four slots.
  chatId <- maybe (throwIO (GateFailure "Chat has no window id"))  pure
    (PanelSpec.expectedCloseId =<< PanelSpec.lookupPanelSpec "Chat")
  forM_ (zip [0 :: Int ..] [DockTL, DockBL, DockTR, DockBR]) $ \(wire, slot) -> do
    guiState <- newGUIStateWith PanelSpec.defaultPanelState
    processUIEvents guiState [PanelDroppedOnCorner chatId wire]
    layout <- readIORef (gsDockLayout guiState)
    open <- readIORef (gsPanelOpen guiState)
    requests <- readIORef (gsPanelPlacementRequests guiState)
    let tag suffix = "dock.corner.drop." ++ show slot ++ "." ++ suffix
    gateAssert (tag "slot") (Map.lookup slot (dlSlots layout) == Just "Chat")
    gateAssert (tag "only-slot")
      (length (filter (== "Chat") (Map.elems (dlSlots layout))) == 1)
    gateAssert (tag "panel-opened") (Map.lookup "Chat" open == Just True)
    -- The SAME placement request /dock and the Dock Manager buttons enqueue —
    -- the FloatWindow that detaches the window from any ImGui node, without
    -- which applyDock's _Always quarter rect is silently ignored.
    gateAssert (tag "queued-float-request")
      (requests == [RequestPanelDock "Chat" slot False])

    -- The rect really is a QUADRANT of the live band.
    let (bandTop, bandBot) = dockBand 69 1.5 True True 1080
        (x, y, w, h) = dockSlotRect bandTop bandBot 1920 1 layout slot
        halfH = (bandBot - bandTop) / 2
        isBottom = slot == DockBL || slot == DockBR
        isRight  = slot == DockTR || slot == DockBR
    gateAssert (tag "half-height") (abs (h - halfH) < 0.01 && h > 0)
    gateAssert (tag "vertical-anchor")
      (abs (y - (if isBottom then bandTop + halfH else bandTop)) < 0.01)
    gateAssert (tag "horizontal-anchor")
      (abs (x - (if isRight then 1920 - w else 0)) < 0.01)
    gateAssert (tag "not-full-height") (h < (bandBot - bandTop))
    gateAssert (tag "not-full-width") (w < 1920)
    -- 2026-09-20 (dC, R95a): the band's BOTTOM edge is the bottom bar's own top edge
    -- (renderBottomBar draws at winH - stripHeight 23 uiScale = 35px at 1.5x), not the
    -- historical 48*uiScale reserve that also budgeted the favourites row and left
    -- exactly one bar-height (37px) of daylight under a bottom corner slot.  The
    -- owner's gate on the R93c dock fix: "it stops one bar-height short of the bottom
    -- bar (fill to it)".
    let barH = fromIntegral (ceiling (23 * 1.5 :: Double) :: Int) :: Float
    gateAssert (tag "bottom-is-bar-top")
      (abs (bandBot - (1080 - barH)) < 0.01)

  -- A drop carrying a slot the engine could never have drawn, or a window id no
  -- panel owns, must change nothing at all.
  forM_ [(chatId, 7 :: Int), (0, 0), (999999, 1)] $ \(wid, wire) -> do
    guiState <- newGUIStateWith PanelSpec.defaultPanelState
    processUIEvents guiState [PanelDroppedOnCorner wid wire]
    layout <- readIORef (gsDockLayout guiState)
    requests <- readIORef (gsPanelPlacementRequests guiState)
    let why = "w" ++ show wid ++ "s" ++ show wire
    gateAssert ("dock.corner.drop.rejected.no-slot." ++ why) (Map.null (dlSlots layout))
    gateAssert ("dock.corner.drop.rejected.no-request." ++ why) (null requests)
  putStrLn "CHECK dock.corner.drop PASS"

assertStaticPanelAuthority :: FilePath -> IO ()
assertStaticPanelAuthority root = do
  let panelsPath = root </> "src" </> "Viewer" </> "GUI" </> "Panels.hs"
      statePath = root </> "src" </> "Viewer" </> "GUI" </> "PanelState.hs"
      specPath = root </> "src" </> "Viewer" </> "GUI" </> "PanelSpec.hs"
      uiTypesPath = root </> "src" </> "Viewer" </> "UITypes.hs"
  panelsSource <- readFile panelsPath
  stateSource <- readFile statePath
  gateAssert "old 2001..2045 X guard remains"
    (not ("bid >= 2001 && bid <= 2045" `isInfixOf` panelsSource))
  gateAssert "old forward toggle table remains"
    (not (any (\line -> "panelToggleId \"" `isInfixOf` line && "=" `isInfixOf` line)
      (lines panelsSource)))
  gateAssert "old reverse toggle table remains"
    (not ("panelNameFromToggleId 2001" `isInfixOf` stateSource))
  sourceFiles <- listHaskellFiles (root </> "src")
  renderedSources <- fmap concat $ forM
    [path | path <- sourceFiles, path /= specPath] readFile
  -- 2026-11-04 (gate G1): NAMED exemptions, not a wider scan.  A direct emitter passes only when
  -- its line's ONLY BeginWindow names one listed title AND the line sits in that title's one
  -- owner file; any other direct emitter still fails below.  Each exemption must still be
  -- emitted where it says, so a stale entry fails too.
  let exemptions = [ (root </> owner, title, reason) | (owner, title, reason) <- topLevelWindowExemptions ]
      exemptNeedle title = "BeginWindow \"" ++ title ++ "\""
      exempted path line = any
        (\(ownerPath, title, _) ->
            path == ownerPath
            && exemptNeedle title `isInfixOf` line
            && length (filter ("BeginWindow" `isPrefixOf`) (tails line)) == 1)
        exemptions
  directEmitters <- fmap concat $ forM
    [path | path <- sourceFiles, path /= specPath, path /= uiTypesPath] $ \path -> do
      source <- readFile path
      pure [(path, lineNumber, line)
           | (lineNumber, line) <- zip [1 :: Int ..] (lines source)
           , isDirectWindowEmitter line
           , not (exempted path line)]
  gateAssert ("top-level window emitter bypasses PanelSpec: " ++ show directEmitters)
    (null directEmitters)
  forM_ exemptions $ \(ownerPath, title, _) -> do
    ownerExists <- doesFileExist ownerPath
    ownerSource <- if ownerExists then readFile ownerPath else pure ""
    gateAssert ("window exemption is stale (not emitted in its owner " ++ ownerPath ++ "): " ++ title)
      (exemptNeedle title `isInfixOf` ownerSource)
  putStrLn ("CHECK panels.window-exemptions PASS n=" ++ show (length exemptions) ++ " "
            ++ intercalate "; " [title ++ " (" ++ reason ++ ")" | (_, title, reason) <- exemptions])
  forM_ [spec | spec <- PanelSpec.panelSpecs, PanelSpec.expectedWindow spec /= Nothing] $ \spec -> do
    let name = T.unpack (PanelSpec.canonicalName spec)
        commandNeedle = "panelWindowCommand \"" ++ name ++ "\""
        dynamicNeedle = "panelWindowWithTitle \"" ++ name ++ "\""
        -- 2026-11-04 (gate G1): the third emitter of the family (09-13, per-instance close id;
        -- IMPopout) was never added here, so its manifest row read as unconsumed.
        closeNeedle = "panelWindowWithClose \"" ++ name ++ "\""
        -- 2026-12-22: the windows that a script opens get theirs from Panels.scriptWindow, which takes the name.  The
        -- script_box suite runs the renderers and finds the windows in their commands.
        scriptNeedle = "scriptWindow gs \"" ++ name ++ "\""
    gateAssert ("renderer does not consume manifest row: " ++ name)
      (any (`isInfixOf` renderedSources) [commandNeedle, dynamicNeedle, closeNeedle, scriptNeedle])
  panelSubmit <- readFile (root </> "src" </> "Viewer" </> "Frame" </> "PanelSubmit.hs")
  gateAssert "RLV PanelSubmit owner drift"
    ("isOpen' \"RLV\"" `isInfixOf` panelSubmit && "renderRLVPanel" `isInfixOf` panelSubmit)
  gateAssert "AvatarEditor PanelSubmit owner drift"
    ("myAvatar (isOpen' \"AvatarEditor\")" `isInfixOf` panelSubmit && "when onlyMyAvatar $ do" `isInfixOf` panelSubmit)

listHaskellFiles :: FilePath -> IO [FilePath]
listHaskellFiles directory = do
  entries <- listDirectory directory
  nested <- forM entries $ \entry -> do
    let path = directory </> entry
    isDirectory <- doesDirectoryExist path
    if isDirectory
      then listHaskellFiles path
      else pure [path | takeExtension path == ".hs"]
  pure (concat nested)

-- | Top-level windows that are deliberately NOT PanelSpec surfaces (gate G1, 2026-11-04):
-- (owner file under the repo root, exact ImGui title, reason read from the code).  Both are
-- PRE-SESSION: they exist only in the login-menu loop's offline shot mode, before any session,
-- where there is no panel state for a manifest row to describe.  A window a player can reach
-- in a live session belongs in PanelSpec instead (StatsBar and BroadcastBadge went there).
topLevelWindowExemptions :: [(FilePath, String, String)]
topLevelWindowExemptions =
  [ ( "src" </> "Viewer" </> "PreSession.hs", "##ui-pick-canvas"
    , "pre-session: drawMenuFrameWith's full-window backdrop, drawn only under a People/status shot overlay" )
  , ( "src" </> "Viewer" </> "PreSession.hs", "##components-status"
    , "pre-session: status strip of the synthetic LoginShotComponents gallery fixture, offline only" )
  , ( "src" </> "Viewer" </> "GUI" </> "ImportDialog.hs", "Bring your things over from another viewer##hs_import"
    , "pre-session first-launch import window, LivePreSession only" )
    -- [BETAGATE] duet 2026-12-06 (queue item 42): both drawn only by the interactive login menu (PreSession's
    -- menuLoop via Viewer.BetaUpdate), never in a session; the world process has no beta surface.
  , ( "src" </> "Viewer" </> "BetaGate.hs", "##hs_betaline"
    , "pre-session beta expiry / new-version line under the account chooser, login menu only" )
  , ( "src" </> "Viewer" </> "BetaGate.hs", "##hs_betagate"
    , "pre-session update-only window (beta ended or update required), login menu only" )
    -- [SUITE] 12-13: the OpenSuite window (--suite), its own process mode; never drawn in a session.
  , ( "src" </> "Viewer" </> "Suite" </> "Render.hs", "##babysuite"
    , "BabySuite window, opengirl.exe --suite only, its own loop (no login, no world)" )
  ]

isDirectWindowEmitter :: String -> Bool
isDirectWindowEmitter line =
  let stripped = dropWhile isSpace line
      prefixTokens = ["BeginWindow ", "BeginWindowClose "]
      inlineTokens =
        [ "[ BeginWindow ", "[BeginWindow "
        , ", BeginWindow ", ",BeginWindow "
        , "= BeginWindow ", "= BeginWindowClose "
        ]
  in any (`isPrefixOf` stripped) prefixTokens
     || any (`isInfixOf` stripped) inlineTokens

runPanelLifecycle :: PanelSpec.PanelSpec -> IO ()
runPanelLifecycle spec =
  withFreshDirectory ("panel-" ++ T.unpack name) $ \_ -> do
    let seeded = Map.insert name False (Map.map (const False) PanelSpec.defaultPanelState)
    guiState <- newGUIStateWith seeded
    inventory <- newInventoryState
    writeIORef (gsDockLayout guiState) emptyLayout
    writeIORef (gsChatOverlay guiState) False
    harness <- gateHarnessFor guiState inventory

    initialStream <- declaredWindowStream guiState spec
    gateAssert (row "seed.closed") =<< fmap not (surfaceIsOpen guiState spec)
    gateAssert (row "seed.undocked") . Map.null . dlSlots =<< readIORef (gsDockLayout guiState)
    gateAssert (row "seed.no-window") (countDeclared spec initialStream == 0)

    beforeToggle <- stateDigest harness
    toggleResult <- runCommand (ghSurface harness) "ui.panel.toggle" [CmdText "panel" name]
    case PanelSpec.kind spec of
      PanelSpec.Window -> do
        gateAssert (row "toggle.result") (isCmdSucceeded toggleResult)
        gateAssert (row "toggle.open") =<< surfaceIsOpen guiState spec
        -- 2026-11-04 (gate G1, item 3): AdvancedGraphics holds its FIRST placement back until the
        -- engine publishes the work-area top (K2b 10-20, Panels.deferUntilWorkTop), bounded at
        -- StatusBar.workTopDeferLimit UI builds.  The gate has no engine (top 0), so those builds are
        -- empty BY DESIGN: walk through them, assert no window inside the bound, then count the
        -- declared window on the first placed build exactly as for every other panel.
        -- 2026-12-08 (backlog (a)): Ellie holds its first placement the same way (its first-use spot
        -- is the band centre), so it walks the same held builds.
        openStream <- if name `elem` ["AdvancedGraphics", "Ellie"]
          then do
            held <- replicateM workTopDeferLimit (declaredWindowStream guiState spec)
            gateAssert (row "toggle.deferred-until-work-top")
              (all ((== 0) . countDeclared spec) held)
            declaredWindowStream guiState spec
          else declaredWindowStream guiState spec
        gateAssert (row "toggle.exact-window") (countDeclared spec openStream == 1)
      _ -> do
        gateAssert (row "toggle.capability-rejection") (isCmdInvalid toggleResult)
        afterToggle <- stateDigest harness
        gateAssert (row "toggle.rejection-mutated") (beforeToggle == afterToggle)

    case PanelSpec.dockPolicy spec of
      PanelSpec.Dockable -> exerciseDockable harness spec
      PanelSpec.NotDockable _ -> exerciseNotDockable harness spec

    when (PanelSpec.kind spec == PanelSpec.Window) $
      exerciseWindowCloseRoutes harness spec

    -- Chrome has no public panel command but its explicit persistence contract
    -- still needs a positive open-state case.
    when (PanelSpec.kind spec == PanelSpec.Chrome) $
      modifyIORef' (gsPanelOpen guiState) (Map.insert name True)
    exercisePersistence harness spec

    let capability = case PanelSpec.kind spec of
          PanelSpec.Window -> case PanelSpec.dockPolicy spec of
            PanelSpec.Dockable -> "window+dock"
            PanelSpec.NotDockable _ -> "window+no-dock"
          PanelSpec.Chrome -> "chrome:public-toggle-and-dock-rejected"
          PanelSpec.Overlay -> "overlay:public-toggle-and-dock-rejected"
          PanelSpec.Modal -> "modal:public-toggle-and-dock-rejected"
    putStrLn ("PANEL " ++ T.unpack name ++ " PASS capability=" ++ capability)
  where
    name = PanelSpec.canonicalName spec
    row suffix = "panel." ++ T.unpack name ++ "." ++ suffix

exerciseDockable :: GateHarness -> PanelSpec.PanelSpec -> IO ()
exerciseDockable harness spec = do
  let guiState = ghState harness
      name = PanelSpec.canonicalName spec
      sentinels = Map.fromList
        [ (DockTL, "__sentinel.TL")
        , (DockBL, "__sentinel.BL")
        , (DockTR, "__sentinel.TR")
        , (DockBR, "__sentinel.BR")
        ]
  writeIORef (gsDockLayout guiState) (DockLayout sentinels Map.empty)
  forM_ allSlots $ \slot -> do
    before <- readIORef (gsDockLayout guiState)
    result <- runCommand (ghSurface harness) "ui.dock"
      [CmdText "panel" name, CmdText "slot" (T.pack (slotText slot))]
    after <- readIORef (gsDockLayout guiState)
    let expectedSlots = Map.insert slot name (Map.filter (/= name) (dlSlots before))
    gateAssert (label name slot "result") (isCmdSucceeded result)
    gateAssert (label name slot "open") =<< surfaceIsOpen guiState spec
    gateAssert (label name slot "one-slot")
      (length (filter (== name) (Map.elems (dlSlots after))) == 1)
    gateAssert (label name slot "prior-cleared-and-unrelated-stable")
      (dlSlots after == expectedSlots)
    -- QUARTER DOCKING (2026-09-14): the corner rect is cut from the LIVE dock
    -- band, so the gate must reconstruct the same band the renderer will use
    -- rather than assert a baked 1.5x-scale rectangle.
    bandWorkTop <- getWorkAreaTop
    bandScale   <- (1.5 *) <$> readIORef (gsUiScale guiState)
    bandOpen    <- readIORef (gsPanelOpen guiState)
    let bandIsOpen n = Map.findWithDefault False n bandOpen
        (bandTop, bandBot) =
          dockBand bandWorkTop bandScale (bandIsOpen "StatsBar") (bandIsOpen "Toolbar") 1080
        baseCommands =
          [ SetWindowPos 9 9
          , SetWindowSize 9 9
          , PanelSpec.panelWindowCommand name
          , EndWindow
          ]
        rendered = applyDock bandTop bandBot 1920 (bandScale / 1.5) after name baseCommands
        (x, y, width, height) = dockSlotRect bandTop bandBot 1920 (bandScale / 1.5) after slot
    gateAssert (label name slot "forced-rectangle")
      (take 3 rendered ==
        [ SetWindowPosAlways x y
        , SetWindowSizeAlways width height
        , PanelSpec.panelWindowCommand name
        ])
    -- On Air's Kit KitBroadcastWindowSize sits between the forced rect and its window (it keeps an
    -- earlier pos/size), so the rect-then-window shape is read with that one command set aside.
    actualStream <- withoutBroadcastSize <$> declaredWindowStream guiState spec
    gateAssert (label name slot "actual-renderer-forced-rectangle")
      (containsCommands
        [ SetWindowPosAlways x y
        , SetWindowSizeAlways width height
        , PanelSpec.panelWindowCommand name
        ]
        actualStream)
    when (name == "Environment" && slot == DockTL) $
      putStrLn "CHECK panel.Environment.dock.TL PASS"
    when (name == "Search" && slot == DockTL) $
      putStrLn "CHECK panel.Search.dock.TL PASS"

  undockPanel (gsDockLayout guiState) name
  afterUndock <- readIORef (gsDockLayout guiState)
  gateAssert ("panel." ++ T.unpack name ++ ".undock.open") =<< surfaceIsOpen guiState spec
  gateAssert ("panel." ++ T.unpack name ++ ".undock.assignment")
    (name `notElem` Map.elems (dlSlots afterUndock))
  let undockedCommands =
        [SetWindowPos 9 9, SetWindowSize 9 9, PanelSpec.panelWindowCommand name, EndWindow]
  gateAssert ("panel." ++ T.unpack name ++ ".undock.no-forced-rectangle")
    (applyDock 69 1008 1920 1 afterUndock name undockedCommands == undockedCommands)
  actualUndocked <- withoutBroadcastSize <$> declaredWindowStream guiState spec
  gateAssert ("panel." ++ T.unpack name ++ ".undock.actual-renderer-no-forced-rectangle")
    (not (hasForcedHeader spec actualUndocked))
  when (name == "Environment") $ putStrLn "CHECK panel.Environment.undock PASS"
  when (name == "Search") $ putStrLn "CHECK panel.Search.undock PASS"
  where
    label name slot suffix =
      "panel." ++ T.unpack name ++ ".dock." ++ slotText slot ++ "." ++ suffix

exerciseNotDockable :: GateHarness -> PanelSpec.PanelSpec -> IO ()
exerciseNotDockable harness spec =
  forM_ allSlots $ \slot -> do
    before <- stateDigest harness
    result <- runCommand (ghSurface harness) "ui.dock"
      [ CmdText "panel" (PanelSpec.canonicalName spec)
      , CmdText "slot" (T.pack (slotText slot))
      ]
    after <- stateDigest harness
    gateAssert (label slot "typed-rejection") (isCmdInvalid result)
    gateAssert (label slot "no-mutation") (before == after)
  where
    label slot suffix = "panel." ++ T.unpack (PanelSpec.canonicalName spec)
      ++ ".dock." ++ slotText slot ++ "." ++ suffix

exerciseWindowCloseRoutes :: GateHarness -> PanelSpec.PanelSpec -> IO ()
exerciseWindowCloseRoutes harness spec = do
  let guiState = ghState harness
      name = PanelSpec.canonicalName spec
      expectedId = PanelSpec.expectedCloseId spec
      toggle = PanelSpec.toggleId spec
  closeId <- maybe (throwIO (GateFailure ("window lacks X id: " ++ T.unpack name))) pure expectedId
  when (PanelSpec.dockPolicy spec == PanelSpec.Dockable) $ do
    _ <- runCommand (ghSurface harness) "ui.dock"
      [CmdText "panel" name, CmdText "slot" "TL"]
    pure ()
  beforeCloseLayout <- readIORef (gsDockLayout guiState)
  processUIEvents guiState [ButtonClicked closeId]
  gateAssert ("panel." ++ T.unpack name ++ ".close.X.closed") . not
    =<< surfaceIsOpen guiState spec
  afterCloseLayout <- readIORef (gsDockLayout guiState)
  gateAssert ("panel." ++ T.unpack name ++ ".close.X.kept-dock")
    (dlSlots beforeCloseLayout == dlSlots afterCloseLayout)
  when (name == "Environment") $ putStrLn "CHECK panel.Environment.close.X PASS"
  when (name == "Search") $ putStrLn "CHECK panel.Search.close.X PASS"

  reopen <- runCommand (ghSurface harness) "ui.panel.toggle" [CmdText "panel" name]
  gateAssert ("panel." ++ T.unpack name ++ ".close.X.reopen-result") (isCmdSucceeded reopen)
  gateAssert ("panel." ++ T.unpack name ++ ".close.X.reopen-open")
    =<< surfaceIsOpen guiState spec
  reopenedLayout <- readIORef (gsDockLayout guiState)
  gateAssert ("panel." ++ T.unpack name ++ ".close.X.reopen-dock")
    (dlSlots reopenedLayout == dlSlots beforeCloseLayout)

  focusId <- maybe (throwIO (GateFailure ("window lacks toggle id: " ++ T.unpack name))) pure toggle
  let actualFocusId = if closeId == focusId then focusId else closeId
  mapped <- closeFocusedPanelByToggleId guiState actualFocusId
  gateAssert ("panel." ++ T.unpack name ++ ".close.ctrl-w.mapping") mapped
  gateAssert ("panel." ++ T.unpack name ++ ".close.ctrl-w.closed") . not
    =<< surfaceIsOpen guiState spec
  _ <- runCommand (ghSurface harness) "ui.panel.toggle" [CmdText "panel" name]
  pure ()

exercisePersistence :: GateHarness -> PanelSpec.PanelSpec -> IO ()
exercisePersistence harness spec = do
  let guiState = ghState harness
      name = PanelSpec.canonicalName spec
  when (PanelSpec.dockPolicy spec == PanelSpec.Dockable) $ do
    _ <- runCommand (ghSurface harness) "ui.dock"
      [CmdText "panel" name, CmdText "slot" "TL"]
    pure ()
  savePanelStateSnapshot guiState "gui_state.txt"
  saveDockLayout (gsDockLayout guiState) "dock_layout.txt"
  panelBytes1 <- BS.readFile "gui_state.txt"
  dockBytes1 <- BS.readFile "dock_layout.txt"
  loadedPanels <- loadPanelState "gui_state.txt"
  loadedDock <- loadDockLayout "dock_layout.txt"
  reloaded <- newGUIStateWith loadedPanels
  writeIORef (gsDockLayout reloaded) loadedDock
  let expectedOpen = case PanelSpec.persistence spec of
        PanelSpec.ChromeOpen -> True
        PanelSpec.DockedOpenOnly -> PanelSpec.dockPolicy spec == PanelSpec.Dockable
        PanelSpec.Never -> False
      actualOpen = Map.findWithDefault False name loadedPanels
      expectedSlots = if PanelSpec.dockPolicy spec == PanelSpec.Dockable
        then Map.singleton DockTL name
        else Map.empty
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.open")
    (actualOpen == expectedOpen)
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.dock")
    (dlSlots loadedDock == expectedSlots)
  savePanelStateSnapshot reloaded "gui_state.2.txt"
  saveDockLayout (gsDockLayout reloaded) "dock_layout.2.txt"
  panelBytes2 <- BS.readFile "gui_state.2.txt"
  dockBytes2 <- BS.readFile "dock_layout.2.txt"
  panels2 <- loadPanelState "gui_state.2.txt"
  dock2 <- loadDockLayout "dock_layout.2.txt"
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.parsed-panel-canonical")
    (loadedPanels == panels2)
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.parsed-dock-canonical")
    (dlSlots loadedDock == dlSlots dock2 && dlSlotShares loadedDock == dlSlotShares dock2)
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.normalized-panel-bytes")
    (normalizeBytes panelBytes1 == normalizeBytes panelBytes2)
  gateAssert ("panel." ++ T.unpack name ++ ".persistence.normalized-dock-bytes")
    (normalizeBytes dockBytes1 == normalizeBytes dockBytes2)

normalizeBytes :: BS.ByteString -> BS.ByteString
normalizeBytes = BS.filter (/= 13)

surfaceIsOpen :: GUIState -> PanelSpec.PanelSpec -> IO Bool
surfaceIsOpen guiState spec = case PanelSpec.canonicalName spec of
  "ChatOverlay" -> readIORef (gsChatOverlay guiState)
  name -> Map.findWithDefault False name <$> readIORef (gsPanelOpen guiState)

declaredWindowStream :: GUIState -> PanelSpec.PanelSpec -> IO [UICmd]
declaredWindowStream guiState spec = do
  open <- surfaceIsOpen guiState spec
  if not open || PanelSpec.expectedWindow spec == Nothing
    then pure []
    else case PanelSpec.renderOwner spec of
      PanelSpec.Panels -> do
        inventory <- newInventoryState
        areaSearch <- newAreaSearchState
        renderAllPanels guiState PanelContext
          { pcFrameCount = 1
          , pcFps = 60
          , pcObjectCount = 0
          , pcDrawCalls = 0
          , pcTexCount = 0
          , pcSceneObjects = []
          , pcCamPos = (128, 128, 25)
          , pcAreaSearch = Just areaSearch
          , pcFrameMs = 16
          , pcGpuMs = 0
          , pcCpuMs = 0
          , pcTexStats = (0, 0, 0)
          , pcMeshStats = (0, 0, 0)
          , pcCulledCount = 0
          , pcTotalObjects = 0
          , pcRegionName = "gate-region"
          , pcNetStats = (0, 0, 0, 0)
          , pcNetRates = (0, 0, 0, 0)
          , pcMeshCount = 0
          , pcSculptCount = 0
          , pcAvatarCount = 0
          , pcCamFwd = (0, 1, 0)
          , pcBalance = 0
          , pcInventory = Just inventory
          , pcParcelName = "gate-parcel"
          , pcWinWidth = 1920
          , pcWinHeight = 1080
          , pcAnimStats = (0, 0, 0)
          , pcAnimPlaying = 0
          , pcRegionHandle = 0
          , pcSimAccess = 13
          }
      PanelSpec.PanelSubmit -> case PanelSpec.canonicalName spec of
        "AvatarEditor" -> newAvatarEditorState >>= \st -> renderAvatarEditor guiState st True
        "RLV" -> newRLVStateData >>= renderRLVPanel
        name -> throwIO (GateFailure ("unknown PanelSubmit owner: " ++ T.unpack name))
      PanelSpec.Other owner ->
        throwIO (GateFailure ("window owner has no in-process renderer: " ++ T.unpack owner))

containsCommands :: [UICmd] -> [UICmd] -> Bool
containsCommands wanted observed = any (wanted `isPrefixOf`) (tails observed)

withoutBroadcastSize :: [UICmd] -> [UICmd]
withoutBroadcastSize = filter (not . isBroadcastSize)
  where
    isBroadcastSize (Kit KitBroadcastWindowSize _ _ _ _ _) = True
    isBroadcastSize _ = False

hasForcedHeader :: PanelSpec.PanelSpec -> [UICmd] -> Bool
hasForcedHeader spec commands = any forced (tails commands)
  where
    header = PanelSpec.panelWindowCommand (PanelSpec.canonicalName spec)
    forced (SetWindowPosAlways _ _ : SetWindowSizeAlways _ _ : actual : _) = actual == header
    forced _ = False

countDeclared :: PanelSpec.PanelSpec -> [UICmd] -> Int
countDeclared spec commands = case PanelSpec.expectedWindow spec of
  Nothing -> 0
  Just _ -> length (filter (== PanelSpec.panelWindowCommand (PanelSpec.canonicalName spec)) commands)

isCmdSucceeded :: CmdResult -> Bool
isCmdSucceeded CmdSucceeded{} = True
isCmdSucceeded _ = False

isCmdInvalid :: CmdResult -> Bool
isCmdInvalid CmdInvalidArgs{} = True
isCmdInvalid _ = False

slotText :: DockSlot -> String
slotText DockTL = "TL"
slotText DockBL = "BL"
slotText DockTR = "TR"
slotText DockBR = "BR"

environmentRangeNegativeControl :: IO ()
environmentRangeNegativeControl = do
  failures <- fmap concat $ forM [("Environment", 2060), ("Ellie", 2061), ("Search", 2043)] $ \(name, closeId) ->
    withFreshDirectory ("legacy-range-" ++ T.unpack name) $ \_ -> do
      guiState <- newGUIStateWith (Map.insert name True PanelSpec.defaultPanelState)
      legacyRangeClose guiState closeId
      stillOpen <- Map.findWithDefault False name <$> readIORef (gsPanelOpen guiState)
      pure ["panel." <> name <> ".close.X" | stillOpen]
  gateAssert "old-range mutation did not isolate Environment/Ellie close.X"
    (failures == ["panel.Environment.close.X", "panel.Ellie.close.X"])
  putStrLn "NEGCTL fault=old-range-guard failures=panel.Environment.close.X,panel.Ellie.close.X search=PASS class=PANEL_ENVIRONMENT"

legacyRangeClose :: GUIState -> Word32 -> IO ()
legacyRangeClose guiState windowId
  | windowId >= 2001 && windowId <= 2045 =
      case panelNameFromToggleId windowId of
        Just name -> modifyIORef' (gsPanelOpen guiState) (Map.insert name False)
        Nothing -> pure ()
  | otherwise = pure ()

printPanelDrift :: IO ()
printPanelDrift = do
  let toggleSet = Set.fromList oldToggleNames
      dockSet = Set.fromList oldDockNames
      rangeSet = Set.fromList oldEffectiveRangeCloseNames
  putStrLn ("DRIFT old43-minus-old27=" ++ renderSet (toggleSet `Set.difference` dockSet))
  putStrLn ("DRIFT old27-minus-old43=" ++ renderSet (dockSet `Set.difference` toggleSet))
  putStrLn ("DRIFT old43-minus-old-range=" ++ renderSet (toggleSet `Set.difference` rangeSet))
  putStrLn ("DRIFT old-range-minus-old43=" ++ renderSet (rangeSet `Set.difference` toggleSet))
  putStrLn ("DRIFT old27-minus-old-range=" ++ renderSet (dockSet `Set.difference` rangeSet))
  putStrLn ("DRIFT old-range-minus-old27=" ++ renderSet (rangeSet `Set.difference` dockSet))
  where
    renderSet values
      | Set.null values = "(none)"
      | otherwise = intercalate "," (map T.unpack (Set.toAscList values))

-- 2026-09-13: the login keyring became one state per OAuth provider. These
-- fixtures only ever cared about the runtime verdict, so give every provider
-- the same one.
gateKeyring :: OAuthRuntimeStatus -> [OAuthProviderState]
gateKeyring status =
  [OAuthProviderState provider status OAuthNotSignedIn | provider <- [minBound .. maxBound]]

oldToggleNames :: [Text]
oldToggleNames =
  [ "Console", "Chat", "Friends", "Nearby", "AreaSearch", "Perf", "Derender"
  , "Network", "IM", "Minimap", "Inventory", "Groups", "MeshUpload", "EventSearch"
  , "Landmarks", "PlacesSearch", "MuteList", "Worn", "Notifications", "RecentItems"
  , "AboutLand", "GroupSearch", "Outfits", "RegionInfo", "WorldMap", "PeopleSearch"
  , "QuickSearch", "Preferences", "Environment", "DockManager", "Emoji", "QuickActions"
  , "ChatOverlay", "RLV", "Voice", "BabyGrid", "GroupChat", "AvatarEditor", "BuildTools"
  , "LandTools", "Search", "Music", "DJ"
  ]

-- 2026-10-28 (gate-green item 3): plus the six non-dockable utility windows that came after
-- Ellie, in PanelSpec order right after QuickActions: GameMenu (09-12), Camera, Avatars,
-- CollisionCamera, EllieControls (09-13), AdvancedGraphics (09-14).  Each has its own toggle
-- id and window in PanelSpec (code right, this list was old): 43 + 1 + 6 = 50 = the toggle count.
currentToggleNames :: [Text]
currentToggleNames =
  let (beforeDock, fromDock) = break (== "DockManager") oldToggleNames
      (throughQuickActions, fromChatOverlay) = break (== "ChatOverlay") fromDock
      laterUtilityToggles =
        ["GameMenu", "Camera", "Avatars", "CollisionCamera", "EllieControls", "AdvancedGraphics"]
  in beforeDock ++ ["Ellie"] ++ throughQuickActions ++ laterUtilityToggles ++ fromChatOverlay

oldDockNames :: [Text]
oldDockNames =
  [ "Chat", "Console", "Friends", "Nearby", "Groups", "Inventory", "IM", "WorldMap"
  , "EventSearch", "Minimap", "PeopleSearch", "PlacesSearch", "GroupSearch", "AreaSearch"
  , "MuteList", "Worn", "Notifications", "Landmarks", "Preferences", "AboutLand"
  , "RegionInfo", "Network", "Perf", "Derender", "RecentItems", "Outfits", "Search"
  ]

-- The hand-written close map contained Environment, but its surrounding
-- 2001..2045 guard made 2060 unreachable. Emoji, QuickActions, and ChatOverlay
-- had no entries in that map.
oldEffectiveRangeCloseNames :: [Text]
oldEffectiveRangeCloseNames =
  [ "Console", "Chat", "Friends", "Nearby", "AreaSearch", "Perf", "Derender"
  , "Network", "IM", "Minimap", "Inventory", "Groups", "MeshUpload", "EventSearch"
  , "Landmarks", "PeopleSearch", "PlacesSearch", "WorldMap", "Preferences", "MuteList"
  , "Worn", "Notifications", "RecentItems", "AboutLand", "GroupSearch", "Outfits"
  , "RegionInfo", "QuickSearch", "DockManager", "RLV", "Voice", "BabyGrid", "GroupChat"
  , "AvatarEditor", "BuildTools", "LandTools", "Search", "Music", "DJ"
  ]

-- [CAM-CARRY] camera.dblclick.no-click-action-gate (lane-VIDEO 2026-12-13; Envy: F2 DROPPED) -------------------
-- A double-click sets the orbit whatever its first click did. The first camera kit's F2 gated the orbit on "the
-- first click fired a click action" and refused 16 of his 19 double-clicks (his orbit log 22:35Z: touch boxes, an
-- ordinary couch sit). This reads WndProc's WM_LBUTTONDOWN double-click block (from "Double-left-click detection"
-- to the line that starts a new pair): its binds may only read the clock, the pair's first click
-- (leftClickFirstRef) and Ctrl (c_GetKeyState 0x11); its only branch is Ctrl (-> IM); it still sets the orbit
-- pick; and WndProc imports neither click-action module (Viewer.ObjectPicking, Viewer.WorldClick).
-- NEGCTRL: the dropped F2 block itself (8bd550140, verbatim) must FAIL the same check.
cameraDblClickSuite :: FilePath -> IO ()
cameraDblClickSuite root = do
  src <- readFile (root </> "src" </> "Viewer" </> "WndProc.hs")
  case dblClickGateFree src of
    Left why -> gateAssert ("camera.dblclick.no-click-action-gate: " ++ why) False
    Right () -> pure ()
  let negResult = dblClickGateFree (unlines droppedF2DblClickBlock)
  gateAssert "camera.dblclick.no-click-action-gate.NEGCTRL-dropped-F2-must-fail" (isLeft negResult)
  putStrLn ("CAMERA_DBLCLICK_GATE PASS binds=clock+leftClickFirstRef+Ctrl branch=Ctrl orbit=set"
    ++ " NEGCTRL dropped-F2 fails: " ++ either id (const "PASSED") negResult)

dblClickGateFree :: String -> Either String ()
dblClickGateFree src = do
  let ls = lines (filter (/= '\r') src)
      fromStart = dropWhile (not . ("Double-left-click detection" `isInfixOf`)) ls
      (body, rest) = break ("writeIORef leftClickFirstRef (Just (mx, my, now))" `isInfixOf`) fromStart
      code = filter (not . ("--" `isPrefixOf`)) (map (dropWhile isSpace) (body ++ take 1 rest))
      bindRhs l = listToMaybe [ drop 4 t | t <- tails l, " <- " `isPrefixOf` t ]
      binds = sort (catMaybes (map bindRhs code))
      ifs = [ c | l <- code, Just c <- [stripPrefix "if " l] ]
      allowedBinds = sort [ "queryPerformanceCounter", "queryPerformanceFrequency"
                          , "readIORef leftClickFirstRef", "c_GetKeyState 0x11" ]
      badImports = [ l | l <- ls, "import " `isPrefixOf` l
                       , any (`isInfixOf` l) ["Viewer.ObjectPicking", "Viewer.WorldClick"] ]
  when (null fromStart) $ Left "no \"Double-left-click detection\" block in WndProc.hs"
  when (null rest) $ Left "the block's end (a new pair starts) is missing"
  unless (null badImports) $ Left ("WndProc imports a click-action module: " ++ intercalate " | " badImports)
  unless (binds == allowedBinds) $
    Left ("the block reads more than the clock, the first click and Ctrl: " ++ show binds)
  unless (ifs == ["ctrlState < 0"]) $ Left ("the block branches on more than Ctrl: " ++ show ifs)
  unless (any ("writeIORef pickRef (Just (-(mx + 1), my))" `isInfixOf`) code) $
    Left "the block no longer sets the orbit pick"

-- | NEGCTRL fixture: the first camera kit's WndProc (8bd550140): its two click-action imports + the F2
-- double-click block, verbatim.
droppedF2DblClickBlock :: [String]
droppedF2DblClickBlock =
  [ "import Viewer.ObjectPicking (lastClickFiredRef)"
  , "import Viewer.WorldClick (dblClickOrbits)"
  , "              -- Double-left-click detection: check if second click within 500ms / 10px"
  , "              now <- queryPerformanceCounter"
  , "              freq <- queryPerformanceFrequency"
  , "              maybeFirst <- readIORef leftClickFirstRef"
  , "              case maybeFirst of"
  , "                Just (fx, fy, ft)"
  , "                  | abs (mx - fx) < 10 && abs (my - fy) < 10"
  , "                  , (now - ft) * 1000 `div` freq < 500 -> do"
  , "                    -- Double-left-click sets the orbit point (same path as"
  , "                    -- Alt+click: exact G-buffer pixel, no bounding-sphere guess)."
  , "                    -- Owner bug 09-30: the old avatar-sphere test turned some"
  , "                    -- double-clicks into an IM window instead. IM is now Ctrl+double-click."
  , "                    -- F2 (lane-VIDEO, PEAK live 12-13): NOT when the pair's first click"
  , "                    -- already fired a click action (his first try: sit click + double-click"
  , "                    -- = orbit-follow on the sky board while the seat carried him away)."
  , "                    -- That second click is then swallowed too, so one double-click = one sit."
  , "                    ctrlState <- c_GetKeyState 0x11"
  , "                    if ctrlState < 0"
  , "                      then do"
  , "                        writeIORef dblClickPickRef (Just (mx, my))"
  , "                        putStrLn $ \"[DBLCLICK] ctrl -> IM request at \" ++ show (mx, my)"
  , "                      else do"
  , "                        fired <- readIORef lastClickFiredRef"
  , "                        if dblClickOrbits fired (fx, fy)"
  , "                          then do"
  , "                            writeIORef pickRef (Just (-(mx + 1), my))"
  , "                            putStrLn $ \"[DBLCLICK] orbit at \" ++ show (mx, my)"
  , "                          else do"
  , "                            writeIORef pickRef Nothing"
  , "                            putStrLn $ \"[DBLCLICK] no orbit at \" ++ show (mx, my)"
  , "                                    ++ \": the first click already did the object's click action\""
  , "                    writeIORef leftClickFirstRef Nothing"
  , "                _ -> do"
  , "                  -- F2: a new pair starts; only this click's own action may mark it."
  , "                  writeIORef lastClickFiredRef Nothing"
  , "                  writeIORef leftClickFirstRef (Just (mx, my, now))"
  ]

-- | Widget id bands (lane-NET 2026-12-23). The Mute List's Unmute buttons and the link buttons were both given
-- 1400000000 on two branches: a press on one would have counted as the other. Every "xBase = N" line of WidgetIds.hs is a
-- band; all of them must be apart. Its width is "xSpan", or stands in 'widgetBandWidths'; a new base with neither is red.
-- NEGCTRL: the file with Unmute back at 1400000000, and one with a base of unknown width, must both FAIL.
widgetBandsSuite :: FilePath -> IO ()
widgetBandsSuite root = do
  src <- BSC.unpack <$> BS.readFile (root </> "src" </> "Viewer" </> "GUI" </> "WidgetIds.hs")
  let bands = widgetBands src
      wrong = either (: []) widgetBandClashes bands
      movedBack = unlines [ if "unmuteBase =" `isPrefixOf` l then "unmuteBase = 1400000000" else l | l <- lines src ]
      negMoved = either (: []) widgetBandClashes (widgetBands movedBack)
      negWidth = widgetBands (src ++ "\nnobodyKnowsBase = 1\n")
  gateAssert ("widget_bands.apart: " ++ intercalate " | " wrong) (null wrong)
  gateAssert "widget_bands.reads-the-file" (either (const 0) length bands >= 30)
  gateAssert ("widget_bands.NEGCTRL-unmute-on-the-links: " ++ intercalate " | " negMoved)
    (length negMoved == 1 && all (\w -> "unmuteBase" `isInfixOf` w && "urlBase" `isInfixOf` w) negMoved)
  gateAssert "widget_bands.NEGCTRL-unknown-width-must-fail" (isLeft negWidth)
  putStrLn ("WIDGET_BANDS_GATE PASS bands=" ++ show (either (const 0) length bands) ++ " NEGCTRL " ++ intercalate " | " negMoved)

-- | (name, first id, width), or the bases whose width nobody states.
widgetBands :: String -> Either String [(String, Integer, Integer)]
widgetBands src
  | null unknown = Right [ (n, v, w) | (n, v, Just w) <- found ]
  | otherwise = Left ("no width known for " ++ unwords unknown ++ " (add xSpan, or a line in widgetBandWidths)")
  where
    numbers = [ (name, read digits :: Integer)
              | l <- lines (filter (/= '\r') src)
              , let (name, r1) = span isAlphaNum l
              , not (null name)
              , Just r2 <- [stripPrefix "=" (dropWhile isSpace r1)]
              , let (digits, r3) = span isDigit (dropWhile isSpace r2)
              , not (null digits), all isSpace (take 1 r3) ]
    baseOf name = reverse <$> stripPrefix "esaB" (reverse name)
    width stem = case lookup (stem ++ "Span") numbers of
      Just w -> Just w
      Nothing -> lookup stem widgetBandWidths >>= either (`lookup` numbers) Just
    found = [ (name, v, width stem) | (name, v) <- numbers, Just stem <- [baseOf name] ]
    unknown = [ n | (n, _, Nothing) <- found ]

-- | Bases that share another band's Span, or whose width is written in the comments only.
widgetBandWidths :: [(String, Either String Integer)]
widgetBandWidths =
  [ (n, Left "landmarkRowSpan") | n <- ["landmarkRename", "landmarkRemove", "landmarkRowTeleport"] ]
  ++ [ (n, Left "groupRowSpan") | n <- ["groupChat", "groupActive", "groupLeave", "groupMembers", "groupInfo", "groupNoticeTo"] ]
  ++ [ (n, Left "outfitSpan") | n <- ["outfitLoad", "outfitDelete", "outfitAdd", "outfitUpdate", "outfitRename"] ]
  ++ [ (n, Left "asSpan") | n <- ["asDerender", "asInspect"] ]
  ++ [ ("nearbyMute", Right 100) ]
  ++ [ (n, Right 10) | n <- ["ellieProviderUse", "ellieProviderSignIn", "ellieTryAsk", "ellieTryAskDead"] ]

widgetBandClashes :: [(String, Integer, Integer)] -> [String]
widgetBandClashes bands =
  [ n1 ++ " " ++ show a1 ++ "+" ++ show w1 ++ " and " ++ n2 ++ " " ++ show a2 ++ "+" ++ show w2
  | (n1, a1, w1) : rest <- tails bands, (n2, a2, w2) <- rest, a1 < a2 + w2, a2 < a1 + w1 ]
  ++ [ n ++ " ends past a signed 32-bit id" | (n, a, w) <- bands, a + w - 1 > 2147483647 ]
