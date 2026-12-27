{-# LANGUAGE CPP, OverloadedStrings, ScopedTypeVariables, MagicHash #-}
-- | Shared GUI state for all panels.
-- UDP callbacks write here; frame loop reads and renders via submitUI.
module Viewer.GUI.PanelState
  ( GUIState(..)
  , LogEntry(..)
  , LogLevel(..)
  , ChatMessage(..)
  , FriendInfo(..)
  , NearbyAvatar(..)
  , newGUIState, newGUIStateWith
  , shadowTierTexels
  , shadowTexelsToTier
  , RenderResolution(..)
  , renderResolutionHeight
  , renderResolutionExtent
  , renderResolutionFromIndex
  , renderResolutionIndex
  , renderResolutionName
  , renderResolutionFromName
  , normalizeAvatarName
  , guiLog, guiLogInfo, guiLogWarn, guiLogError
  , guiAddChat
  , guiAddChatFrom
  , guiChatNews
  , guiSetFriendOnline, guiSetFriendName, guiAddFriend, guiSetFriendRightsGiven
  , guiUpdateNearby
  , guiTogglePanel
  , closeWindowsKeepBars
  , worldMapCentreOn, worldMapShowAt
  , guiDerender, guiDerenderWithName, guiUnderender, guiClearDerender, guiIsDerendered
  , guiSetPick, guiClearPick, guiForgetObjects
  , PickedObject(..)
  , NetRateState(..)
  , newNetRateState, updateNetRates
  , IMMessage(..)
  , IMSession(..)
  , guiAddIMMessage, guiAddGroupIMMessage, groupSessionTitle, guiRetitleGroupSessions
  , guiSetActiveIM, guiSetActiveIMFromClick
  , guiCloseIMSession
  , guiRemoveIMSession
  , guiClearIMUnread, guiOpenIMSession, guiOpenGroupIMSession, guiOpenIMWindow
  , guiPinIMScrollBottom
  , guiConvChildLabel
  , guiToggleIMMute
  , guiCacheName, guiLookupName
  , guiCacheGroupName, guiPartyResolver
  , ScriptDialogData(..)
  , guiSetBalance, guiSetScriptDialog, guiClearScriptDialog
  , guiSetLoadURL, guiClearLoadURL
  , guiSetScriptTp, guiClearScriptTp, guiStepScriptTpWindow
  , guiUpdateSimStats
  , ToastNotification(..), ToastAction(..)
  , guiAddToast, guiAddToastUnlogged, guiAddQuestionToast, guiDismissToast, guiGetToasts
  , PendingNotifType(..), PendingNotification(..)
  , guiAddPendingNotif, guiDismissPendingNotif, guiPopNextModal, guiTakePendingNotif
  , guiOpenOldestPending, pendingAutoShows, nextAutoModal
  , InventoryState(..), InvEntry(..), newInventoryState
  , refreshInventoryActionFrame
  , refreshInvDerived, refreshInvDerivedWith
  , InvDerivedStats(..), invDerivedLiveLine
  , samePtr
  , inventoryIndexOf
  , AvatarProfile(..)
  , guiSetProfile, guiClearProfile
  , guiSetOurAgentId, guiStartProfileEdit, guiCancelProfileEdit
  , guiMuteAvatar, guiUnmuteAvatar, guiIsMuted, guiAddAccountBlocks, guiAddIMMessageAt, storedTimeText, guiNoteAway, guiAwayTick, saveMuteList, loadMuteList
  , guiSetIMTyping, guiSetOurTyping, guiSetBusyMode
  , guiCacheObjectName, guiLookupObjectName
  , ContextMenuData(..)
  , guiOpenContextMenu, guiCloseContextMenu, guiSetContextMenuOwned
  , guiSetPayDialogName, payDialogNamed
  , GroupInfo(..)
  , GroupMemberInfo(..)
  , GroupProfileData(..)
  , GroupRoleInfo(..)
  , GroupTitleInfo(..)
  , guiSetGroupMembers, guiClearGroupMembers
  , groupsRenderOrder
  , guiSetGroupProfile
  , GroupInfoView(..), guiOpenGroupInfo, guiGroupInfoFollows, guiCloseGroupInfo
  , GroupJoinAsk(..), GroupJoinChoice(..), groupJoinChoice, guiAskGroupJoin
  , DebitAsk(..), guiFriendSlots, guiFriendAtSlot, friendRemoveArmed, guiIMSlots, guiIMAtSlot, imNumber
  , PayShown(..), guiPayDrawn, guiPayArmed, payButtonIds, payWhat, debitWhat, joinWhat
  , LinkNumbers(..)
  , guiSetGroupRoles, guiSetGroupTitles
  , savePanelState, savePanelStateSnapshot, loadPanelState
  , savePreferences, loadPreferences
  , PayDialogData(..)
  , guiOpenPayDialog, guiOpenPayDialogWith, guiClosePayDialog, guiApplyPayPrice, guiPayPriceStep
  , guiToggleSoundMuted, guiToggleMusicMuted, soundMutedByDefault
  , EventSearchState(..), EventSearchResult(..), EventDetail(..)
  , newEventSearchState, eventCategories, eventCategoryName
  , PeopleSearchState(..), PeopleSearchResult(..)
  , newPeopleSearchState
  , PlacesSearchState(..), PlacesSearchResult(..), PlaceDetail(..)
  , newPlacesSearchState
  , GroupSearchState(..), GroupSearchResult(..)
  , newGroupSearchState
  , guiAddGroupSearchResults
  , Landmark(..)
  , LandmarkPick(..)
  , LandmarkPopulation(..)
  , landmarkRegionKey
  , ServerLandmark(..), ServerLandmarks(..), emptyServerLandmarks
  , landmarksFolderType, serverLandmarksFrom, serverLandmarkMatches
  , refreshServerLandmarks, guiLandmarkEditComingSoon, guiLandmarkCreateHere
  , landmarkHideSecs, visibleLandmarkRows, landmarkHiddenStep, landmarkComebackLine, clearUndoFor, renameToSend
    -- (oldLocalBookmarksPath / loadOldLocalBookmarks stay PRIVATE: nothing outside this
    -- module may read or write the old file; test/Gate "landmarks" scans for it.)
  , TeleportEntry(..)
  , tpHistoryShown
  , guiAddTeleportHistory, saveTeleportHistory, loadTeleportHistory
  , GroupNotice(..)
  , guiAddGroupNotice, guiAddGroupNoticeAt
  , friendsRenderOrder
  , WorldMapState(..)
  , MapWish(..)
  , mapWishPlace
  , MapRegionInfo(..)
  , MapTileEntry(..)
  , ProfilePic(..)
  , newWorldMapState
  , RegionPick(..)
  , pickRegionByName
  , pickRegionForMap
  , didYouMeanLine
  , guiAddMapRegions
  , guiMarkWorn, guiMarkUnworn, guiApplyCofSnapshot
  , guiAddRecentItem, maxRecentItems
  , saveFriendNotes, loadFriendNotes
  , guiTellSaved
  , guiSetFriendNote, guiGetFriendNote
  , SavedOutfit(..), loadOutfits, guiGetOutfits
  , ServerOutfit(..), findMyOutfitsFolder, serverOutfitRows
  , outfitsImportedFile, loadImportedOutfits, appendImportedOutfit
  , saveChatHistory, loadChatHistory
  , loadUiTheme, saveUiTheme
  , loadUiScale, saveUiScale
  , loadUiFrost, saveUiFrost, clampUiFrost, defaultUiFrost
  , loadWindowedMode, saveWindowedMode
  , SavedWindowRect(..), LaunchRect(..), LaunchRectSource(..)
  , windowRectFile, parseWindowRect, renderWindowRect, captionOnWorkArea, chooseLaunchRect
  , launchRectSourceName, loadWindowRect, saveWorldWindowRect
  , saveIMHistory, saveHistoriesTold, loadIMHistory
  , saveLines
  , guiAddWatch, guiRemoveWatch, guiIsWatched
  , saveWatchlist, loadWatchlist
  , guiAddFavorite, guiRemoveFavorite
  , saveFavorites, loadFavorites
  , DockSlot(..), DockLayout(..), PanelPlacementRequest(..)
  , dockPanel, undockPanel, undockAll, parseDockSlot, panelDockWidth
  , dockShareBaseW, pxToDockShare, panelDockShare, dockSlotWidthPx, dockSharesFromLines, showDockShare
  , dockSlotFromWire, dockSlotToWire
  , canonPanelName
  , saveDockLayout, loadDockLayout
  , saveLayoutPreset, loadLayoutPreset, listLayoutPresets, deleteLayoutPreset
  , PrefsSearchState(..)
  , newPrefsSearchState
  -- Derender (re-exported from Viewer.GUI.Derender)
  , module Viewer.GUI.Derender
    -- * Voice UI state
  , VoiceUIState(..)
  , newVoiceUIState
  , voiceUISetConnected, voiceUISetDisconnected
  , voiceUISetMicMuted, voiceUIToggleMicMute
  , voiceUISetPttMode, voiceUISetPttActive
  , voiceUISetMicVolume, voiceUISetSpeakerVolume
  , voiceUIAddParticipant, voiceUIRemoveParticipant
  , voiceUIUpdateSpeaking
  , VoiceParticipantUI(..)
  , BabyGridPanelStats(..)
  , emptyBabyGridPanelStats, newBabyGridPanelStats, guiUpdateBabyGridStats
  -- Group chat (ChatterBox) session state
  , GroupChatSession(..)
  , newGroupChatSessions
  , guiAddGroupChatSession, guiRemoveGroupChatSession
  , guiGroupChatAgentEnter, guiGroupChatAgentLeave
  , guiSetGroupChatTyping, guiToggleGroupChatParticipantMute
  , gsGroupChatSessions, gsGroupChatActiveTab, gsGroupChatSearch
  , GroupLineStep(..), guiGroupLine, guiGroupStartAnswer, guiGroupNotJoined, guiGroupJoinStep, groupNotSent
    -- * Social enhancements (Phase: SOCIAL)
  , ProfilePick(..)
  , guiSetProfilePicks, guiClearProfilePicks
  , guiGetProfilePicks
  , friendRightCanSeeOnline, friendRightCanSeeMap, friendRightCanModifyObjects
  , friendRightsLabel
  , guiSetFriendRightsHas
  , NearbyFilterMode(..)
  -- Enhanced inventory state (drag-drop, multi-select)
  , InvEnhancedState(..), newInvEnhancedState
  , InvDragSource(..)
  , invEnhToggleMultiSel, invEnhClearMultiSel, invEnhIsMultiSelected
  , invEnhStartDrag, invEnhCancelDrag, invEnhCompleteDrop
  , invEnhSetActiveTab
  , BuildState(..)
  , defaultBuildState, newBuildState
  , guiSetBuildSelection, guiClearBuildSelection
  , guiSetBuildObjectProperties, guiSetBuildFaceTextures
  , guiSetBuildObjContents, guiSetBuildScript
  , guiSetBuildRulerPoint
  , guiClearBuildRuler
  -- Unified search panel
  , UnifiedSearchState(..)
  , SearchTab(..)
  , newUnifiedSearchState
  , panelNameFromToggleId, closeFocusedPanelByToggleId
  , defaultCategories
  -- DJ panel (DJ Mode dock)
  , DJState(..), newDJState
  , buildIdRef, setBuildIdFrom, getBuildId
  ) where

import qualified Viewer.GUI.PeopleModel as PeopleModel
import qualified Viewer.GUI.Broadcast as Broadcast
import Data.IORef
import Viewer.CameraWall (CameraWallKnobs, defaultCameraWallKnobs, flushCameraWallConfig)
import Viewer.GraphicsPrefs (GraphicsKnobs, defaultGraphicsKnobs, flushGraphicsConfig)
import Viewer.MapSharp (setMapSharpSetting, mapSharpSettingFromInt)  -- MAT S3 "Sharp material maps"
import qualified Viewer.GUI.WidgetIds as W
import Viewer.StrictPublish (atomicModifyIORefForced_, atomicWriteIORefForced)  -- guiSetContextMenuOwned: recv-thread publish; inventoryIndexOf
import Data.Bits ((.&.))
import Data.Char (toLower, toUpper)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.ForeignPtr (ForeignPtr)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Data.List (intercalate, isSuffixOf, nub, sortBy, sortOn)
import Data.Ord (comparing)
import Data.Sequence (Seq, (|>))
import Data.Time.Clock (getCurrentTime, UTCTime(..), diffUTCTime, addUTCTime)
import GHC.Clock (getMonotonicTime)
import Data.Time.Calendar (Day(ModifiedJulianDay))
import Control.Concurrent (forkIO)
import Control.Monad (unless, void, when)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.ByteString as BS
import LLCommon.UUID (LLUUID, nullUUID, uuidToString)
import Viewer.ParcelMusicCore (ParcelGeneral, parcelGeneralUnknown)
import Viewer.NameLookup (LookupKind(..))
import qualified Viewer.GUI.GroupTitle as GroupTitle
import Viewer.GUI.StatusBar (sltLocalTime)
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.ScriptPrompts as ScriptPrompts
import qualified Viewer.GroupNoticeBody as GNB
import qualified Viewer.IMDialog as IMD
import Viewer.GUI.EventSearch
import Viewer.GUI.GroupSearch
import Viewer.GUI.PeopleSearch
import Viewer.GUI.PlacesSearch
import Text.Read (readMaybe)
import System.IO (withFile, IOMode(..), hGetContents', stderr, Handle, hSetEncoding, mkTextEncoding, utf8, hFlush, stdout)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.FilePath ((</>), takeBaseName, takeExtension)
import qualified Viewer.DevRoot as DevRoot
import Control.Exception (catch, evaluate, SomeException)
import Viewer.GUI.UploadPanel (UploadPanel, newUploadPanel)
import Viewer.GUI.Derender
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.AnnotationTool as Annot
import qualified Viewer.Frame.AvatarBudget as AvBudget
import Viewer.RLVState (RLVStateData)
import Viewer.RLVLocks (RLVGate)
import Viewer.CameraDefaults (CameraDefaults, loadCameraDefaults, cdAngle, cdDistance)
import Viewer.AvatarPrefs (AvatarPrefs(..), loadAvatarPrefs)
import Viewer.Ellie.Types (EllieState, newEllieState)
import Viewer.UIFFI (getDockedPanelIds)
import Viewer.Win32 (HWND, getScreenSize, workFractionRect, captureWindowedRect)
import Data.Int (Int32)
import Viewer.InventoryModel
import Viewer.InventoryDerived (InvDerived(..), DerivedNeg(..), fullDerived, stepDerivedWith, derivedWarnings)
import Viewer.Library (LibraryState, newLibraryState)
import Viewer.UITypes (UICmd)
import System.Environment (lookupEnv)
import Numeric (showFFloat)
import Viewer.GUI.InventoryRows (BrowseMemo)
import qualified Viewer.SmallFileWriter as SFW
import qualified Viewer.SafeFile as SafeFile
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import System.IO.Unsafe (unsafePerformIO)

data LogLevel = LogNormal | LogInfo | LogWarning | LogError
  deriving (Show, Eq, Ord)

data LogEntry = LogEntry
  { leLevel   :: !LogLevel
  , leMessage :: !Text
  , leTime    :: !Text       -- ^ "HH:MM:SS" timestamp
  } deriving (Show)

data ChatMessage = ChatMessage
  { cmFrom     :: !Text
  , cmMessage  :: !Text
  , cmChatType :: !Int
  , cmTime     :: !Text   -- ^ "HH:MM" timestamp
  -- ^ Who said it, as a UUID string -- the ONLY reliable way to find them again.
  -- Empty when there is no single resident behind the line: object chat, relay
  -- chat, system/bracket-tag rows, our own echo, and history reloaded from disk.
  --
  -- Names are NOT identity (yeuph 2026-09-13, with a log): clicking "Resident
  -- A" in chat printed "[Camera] Resident A not nearby" four times while
  -- the click on "Resident B" worked. The click was matching the chat
  -- sender STRING against naName in the nearby list, and the two sides come from
  -- different places -- display name vs legacy "First Last", " Resident"
  -- stripped or not, a speaker lifted out of a relay body -- so for some
  -- residents the strings simply never match. Carry the key instead.
  , cmSource   :: !Text
  } deriving (Show)

data FriendInfo = FriendInfo
  { fiName     :: !Text
  , fiOnline   :: !Bool
  , fiRightsGiven :: !Int
  , fiRightsHas   :: !Int
  } deriving (Show)

data PickedObject = PickedObject
  { poLocalID :: !Word32
  , poFullID  :: !LLUUID   -- ^ Full UUID of the object
  , poName    :: !Text
  , poPosX    :: !Float
  , poPosY    :: !Float
  , poPosZ    :: !Float
  , poType    :: !Text   -- ^ "Prim", "Mesh", "Sculpt", "Avatar"
  , poOwnerUUID :: !Text  -- ^ Owner UUID string (empty until ObjectPropertiesFamily)
  , poDescription :: !Text -- ^ Object description (empty until ObjectPropertiesFamily)
  , poGroupUUID :: !Text       -- ^ Group UUID string
  , poOwnerMask :: !Word32     -- ^ Owner permission mask
  , poNextOwnerMask :: !Word32 -- ^ Next-owner permission mask
  , poSaleType :: !Word8       -- ^ 0=not for sale, 1=original, 2=copy, 3=contents
  , poSalePrice :: !Int        -- ^ Sale price in L$
  } deriving (Show)

data NearbyAvatar = NearbyAvatar
  { naUUID     :: !Text   -- ^ Agent UUID string
  , naName     :: !Text   -- ^ Display name (may be UUID if not yet resolved)
  , naX        :: !Float
  , naY        :: !Float
  , naZ        :: !Float
  } deriving (Show)

data IMMessage = IMMessage
  { imFrom    :: !Text
  , imText    :: !Text
  , imTime    :: !Text    -- ^ "HH:MM" timestamp
  , imIsMe    :: !Bool    -- ^ True if sent by us
  } deriving (Show)

-- | A single IM conversation (P2P or group).
-- Keyed by the partner/group UUID (as raw ByteString for Ord).
data IMSession = IMSession
  { isPartnerName :: !Text
  , isMessages    :: !(Seq IMMessage)
  , isScrollBottom :: !Bool
  , isUnread      :: !Int       -- ^ Unread message count (reset when window is visible)
  , isGroup       :: !Bool      -- ^ True for group chat sessions
  , isWindowOpen  :: !Bool      -- ^ True when popped out as floating window
  , isTyping      :: !Bool      -- ^ True when partner is typing
  , isOurTyping   :: !Bool      -- ^ True when we are typing (sent dialog 41 to partner)
  , isMuted       :: !Bool      -- ^ True when notifications are suppressed for this conversation
  } deriving (Show)

-- | Action that can be taken on a toast notification.
data ToastAction = ToastAction
  { taLabel  :: !Text          -- ^ Button label ("Accept", "Decline", "TP", etc.)
  , taId     :: !Word32        -- ^ Button ID for event routing
  } deriving (Show)

-- | A transient notification popup.
data ToastNotification = ToastNotification
  { tnId       :: !Word32      -- ^ Unique toast ID
  , tnTitle    :: !Text        -- ^ e.g. "Teleport Offer", "Friendship Request"
  , tnMessage  :: !Text        -- ^ Body text
  , tnActions  :: ![ToastAction]  -- ^ Buttons (empty = info-only, auto-dismiss)
  , tnExpiry   :: !UTCTime     -- ^ Auto-dismiss after this time
  , tnData     :: !BS.ByteString  -- ^ Opaque payload (e.g. sender UUID for accept/decline)
  } deriving (Show)

-- | Type of actionable pending notification.
data PendingNotifType
  = PendingTPOffer
  | PendingTPRequest
  | PendingFriend
  | PendingGroupInvite
  | PendingObjectOffer   -- ^ an object's offer (IM 9): pnMessage = the item's name, pnSessionData = the offer's ID
  deriving (Show, Eq)

-- | A persistent actionable notification shown as a modal dialog.
data PendingNotification = PendingNotification
  { pnId          :: !Word32          -- ^ Unique notification ID
  , pnType        :: !PendingNotifType
  , pnSenderName  :: !Text            -- ^ Display name of the sender
  , pnMessage     :: !Text            -- ^ Body text (e.g. "Join me at Tiki Lodge!")
  , pnSenderData  :: !BS.ByteString   -- ^ Sender UUID (16 bytes)
  , pnSessionData :: !BS.ByteString   -- ^ Session/transaction UUID (16 bytes)
  , pnGroupId     :: !BS.ByteString   -- ^ Group UUID for group invites (16 bytes), empty otherwise
  , pnReceivedAt  :: !UTCTime         -- ^ When the notification arrived
  } deriving (Show)

-- | State for the inventory panel.
data InventoryState = InventoryState
  { invRootFolderId :: !(IORef LLUUID)        -- ^ Root folder UUID from login
  , invFetchCapUrl  :: !(IORef String)        -- ^ FetchInventoryDescendents2 cap URL
  , invOpenFolders  :: !(IORef (Set.Set String))  -- ^ Set of open folder UUID strings
  , invNodes        :: !(IORef (Map.Map String [InvEntry]))  -- ^ folder UUID -> children
  , invLoading      :: !(IORef (Set.Set String))  -- ^ folders currently being fetched
  , invNoAnswer     :: !(IORef (Map.Map String String))  -- ^ [INV-ASIDE] folder -> its name: no answer even when asked alone
  , invSearchText   :: !(IORef Text)          -- ^ Search filter text
  , invSelectedItem :: !(IORef (Maybe InvEntry))   -- ^ Selected item for properties panel
  , invContextMenu  :: !(IORef (Maybe InvEntry))   -- ^ Item with context menu open
  , invFetched      :: !(IORef (Set.Set String))   -- ^ Folders fully fetched from server
  , invEverRead     :: !(IORef (Set.Set String))   -- ^ Folders merged at least once this session. Written only where invFetched is (InventoryHandler.mergeFetchResultWith); NEVER emptied (Refresh empties invFetched, not this). Its only reset is its creation: newInventoryState, called once per session at login (app/OpenGirl.hs, "Initialize inventory state")
  , invNotComing    :: !(IORef (Set.Set String))   -- ^ Folders no reading is awaited for: the server refused them or left them out of its answer, or the viewer has just made them (empty)
  , invTrashFolderId :: !(IORef LLUUID)            -- ^ Trash folder UUID (type_default=14)
  , invObjectsFolderId :: !(IORef LLUUID)          -- ^ [STEP-A] Objects folder UUID (type_default=6): Take / Take Copy land here
  , invMoveCapUrl   :: !(IORef String)             -- ^ MoveInventoryItem capability URL
  , invUpdateItemCapUrl :: !(IORef String)         -- ^ UpdateInventoryItem cap URL (item rename; TP-refreshed)
  , invAisCapUrl    :: !(IORef String)             -- ^ InventoryAPIv3 (AISv3) cap URL: the COF writer (TP-refreshed)
  , invAppearanceCapUrl :: !(IORef String)         -- ^ UpdateAvatarAppearance cap URL: server rebake (TP-refreshed)
  , invWornState    :: !(IORef WornState)          -- ^ Canonical base item -> typed worn state
  , invActionFrame  :: !(IORef InventoryActionFrame) -- ^ Exact frame-local UI action identity
  , invActionRejects :: !(IORef (Set.Set String))   -- ^ Currently logged duplicate-registration errors
  , invCofFolderId  :: !(IORef (Maybe String))     -- ^ Current Outfit Folder UUID when known
  , invRecentItems  :: !(IORef (Seq InvEntry))     -- ^ Recently received/created items (newest first)
  , invSortMode     :: !(IORef Int)                -- ^ 0=Name, 1=Date (newest first), 2=Type
  , invSortAsc      :: !(IORef Bool)               -- ^ True=ascending, False=descending
  , invTypeFilter   :: !(IORef Int)                -- ^ -1=All, or asset type to filter by
  , invRenaming     :: !(IORef (Maybe (String, Text, Bool)))  -- ^ (uuid, text, isFolder) — active rename
  , invFolderCtx    :: !(IORef (Maybe InvEntry))  -- ^ Folder with context menu open
  , invGivePending  :: !(IORef (Maybe GivePending))  -- ^ The open "Give To..." window: item, people by id, whom the question names
  , invCtxMenuPos   :: !(IORef (Float, Float))    -- ^ Mouse position when context menu opened
  , invFullLoadStarted :: !(IORef Bool)           -- ^ Full-inventory fetch (for search) kicked off once
  , invAutoFetchTried :: !(IORef (String, Set.Set String))  -- ^ [INVROOT] open-but-unfetched folders already auto-fetched, per fetch-cap URL (a TP re-arms)
  , invViewMemo :: !(IORef (Maybe (Map.Map String [InvEntry], (Map.Map String [InvEntry], InventoryIndex, Int))))  -- ^ [INVPRE] renderInventory's whole-tree derivations, keyed by the invNodes map they came from (render thread only)
  , invIndexMemo :: !(IORef (Maybe (Map.Map String [InvEntry], InventoryIndex)))  -- ^ [INV46] the shared inventory index, keyed by the invNodes map it came from ('inventoryIndexOf'; any thread, holds only an evaluated index)
  , invActionMemo :: !(IORef (Maybe (Map.Map String [InvEntry], Seq InvEntry, InventoryActionFrame)))  -- ^ [INVPRE] the action table, keyed by the invNodes map + recent list it came from (render thread only; the OPENGIRL_INV_INCR=0 path)
  , invDerived :: !(IORef (Maybe InvDerived))     -- ^ [INV46] the panel's view / index / count / stable action table, updated per changed raw bucket ('refreshInvDerived'; render thread only)
  , invDerivedStats :: !(IORef InvDerivedStats)   -- ^ [INV46] step counters for the live line (render thread only)
  , invIncr :: !Bool                              -- ^ [INV46] OPENGIRL_INV_INCR (default True; 0 = the whole-map paths). Per state, so inv-filter-bench times both paths in one run
  , invFilterCountMemo :: !(IORef (Maybe (Map.Map String [InvEntry], Text, Int, Int)))  -- ^ [INVSEARCH] F3 "N of M items": N, keyed by (the Browse memo key: [INV46] the view object, or the invNodes map under OPENGIRL_INV_INCR=0; lowered search text, type filter) (render thread only)
  , invBrowseMemo :: !(IORef (Maybe BrowseMemo))  -- ^ [INVFILTER] the Browse rows + search keys, keyed by every input the rows read (Viewer.GUI.InventoryRows; render thread only)
  , invTrashConfirm :: !(IORef (Maybe Int))       -- ^ W4 Empty Trash: Just n = the confirm is showing for n entries in Trash
  , invRlvGate :: !(IORef (Maybe RLVGate))        -- ^ RLV B1 lock gate (Viewer.RLVLocks): every wear / take-off path asks it; Nothing until OpenGirl installs it
  , invAskNames :: !([LLUUID] -> IO ())           -- ^ Received tab: ask the names of these last owners (set at login to MessageWiring.wireInventoryNames; no-op until then)
  , invLib :: !LibraryState                       -- ^ [LIB] the Linden Library (Viewer.Library): its own folders / reads / rows, never in invNodes
  }

newInventoryState :: IO InventoryState
newInventoryState = do
  root <- newIORef nullUUID
  cap <- newIORef ""
  open <- newIORef Set.empty
  nodes <- newIORef Map.empty
  loading <- newIORef Set.empty
  noAnswer <- newIORef Map.empty
  invSearch <- newIORef T.empty
  selItem <- newIORef Nothing
  ctxItem <- newIORef Nothing
  fetched <- newIORef Set.empty
  everRead <- newIORef Set.empty
  notComing <- newIORef Set.empty
  trashId <- newIORef nullUUID
  objectsId <- newIORef nullUUID
  moveCap <- newIORef ""
  updateItemCap <- newIORef ""
  aisCap <- newIORef ""
  appearanceCap <- newIORef ""
  wornState <- newIORef emptyWornState
  actionFrame <- newIORef emptyInventoryActionFrame
  actionRejects <- newIORef Set.empty
  cofFolderId <- newIORef Nothing
  recentItems <- newIORef Seq.empty
  sortMode <- newIORef 0
  sortAsc <- newIORef True
  typeFilter <- newIORef (-1)
  renaming <- newIORef Nothing
  folderCtx <- newIORef Nothing
  givePending <- newIORef Nothing
  ctxPos <- newIORef (500, 350)
  fullLoad <- newIORef False
  autoTried <- newIORef ("", Set.empty)
  viewMemo <- newIORef Nothing
  indexMemo <- newIORef Nothing
  actionMemo <- newIORef Nothing
  derived <- newIORef Nothing
  derivedStats <- newIORef emptyInvDerivedStats
  filterCountMemo <- newIORef Nothing
  browseMemo <- newIORef Nothing
  trashConfirm <- newIORef Nothing
  rlvGate <- newIORef Nothing
  lib <- newLibraryState
  return InventoryState
    { invRootFolderId = root
    , invFetchCapUrl = cap
    , invOpenFolders = open
    , invNodes = nodes
    , invLoading = loading
    , invNoAnswer = noAnswer
    , invSearchText = invSearch
    , invSelectedItem = selItem
    , invContextMenu = ctxItem
    , invFetched = fetched
    , invEverRead = everRead
    , invNotComing = notComing
    , invTrashFolderId = trashId
    , invObjectsFolderId = objectsId
    , invMoveCapUrl = moveCap
    , invUpdateItemCapUrl = updateItemCap
    , invAisCapUrl = aisCap
    , invAppearanceCapUrl = appearanceCap
    , invWornState = wornState
    , invActionFrame = actionFrame
    , invActionRejects = actionRejects
    , invCofFolderId = cofFolderId
    , invRecentItems = recentItems
    , invSortMode = sortMode
    , invSortAsc = sortAsc
    , invTypeFilter = typeFilter
    , invRenaming = renaming
    , invFolderCtx = folderCtx
    , invGivePending = givePending
    , invCtxMenuPos = ctxPos
    , invFullLoadStarted = fullLoad
    , invAutoFetchTried = autoTried
    , invViewMemo = viewMemo
    , invIndexMemo = indexMemo
    , invActionMemo = actionMemo
    , invDerived = derived
    , invDerivedStats = derivedStats
    , invIncr = invIncrOn
    , invFilterCountMemo = filterCountMemo
    , invBrowseMemo = browseMemo
    , invTrashConfirm = trashConfirm
    , invRlvGate = rlvGate
    , invAskNames = \_ -> pure ()
    , invLib = lib
    }

-- | Avatar profile data from AvatarPropertiesReply.
data AvatarProfile = AvatarProfile
  { apAvatarId  :: !String       -- ^ UUID string of the avatar
  , apName      :: !String       -- ^ Display name (from name cache)
  , apImageId   :: !String       -- ^ Profile image UUID string
  , apPartnerId :: !String       -- ^ Partner UUID string
  , apAboutText :: !String       -- ^ About/description text
  , apBornOn    :: !String       -- ^ born date as the server sends it ("M/D/YYYY" live)
  , apFlags     :: !Word32       -- ^ Profile flags
    -- Kept so profile Save can send them back unchanged (AvatarPropertiesUpdate sets every field).
  , apFLImageId   :: !String     -- ^ First Life picture UUID string
  , apFLAboutText :: !String     -- ^ First Life text
  , apProfileURL  :: !String     -- ^ Profile web URL
  , apReadToEnd   :: !Bool       -- ^ the reply held every field to its end; False = never send it back
  } deriving (Show)

-- | Group info from login response.
data GroupInfo = GroupInfo
  { giGroupId :: !String     -- ^ UUID string
  , giName    :: !String     -- ^ Group name
  , giTitle   :: !String     -- ^ Current group title
  } deriving (Show)

-- | A member in a group (from GroupMembersReply).
data GroupMemberInfo = GroupMemberInfo
  { gmiAgentId    :: !String   -- ^ UUID string
  , gmiName       :: !Text     -- ^ Resolved name (or UUID if not yet resolved)
  , gmiTitle      :: !Text     -- ^ Group title for this member
  , gmiIsOnline   :: !Bool     -- ^ Online status
  , gmiIsOwner    :: !Bool     -- ^ Group owner flag
  } deriving (Show)

-- | Group profile data (from GroupProfileReply).
data GroupProfileData = GroupProfileData
  { gpdGroupId     :: !String   -- ^ UUID string
  , gpdName        :: !Text     -- ^ Group name
  , gpdCharter     :: !Text     -- ^ Group charter text
  , gpdFounderId   :: !String   -- ^ Founder UUID string
  , gpdFounderName :: !Text     -- ^ Resolved founder name
  , gpdMemberCount :: !Int      -- ^ Total members
  , gpdRoleCount   :: !Int      -- ^ Total roles
  , gpdMemberFee   :: !Int      -- ^ Membership fee in L$
  , gpdOpenEnroll  :: !Bool     -- ^ Open enrollment
  , gpdShowInList  :: !Bool     -- ^ Listed in search
  , gpdMoney       :: !Int      -- ^ Group L$ balance
  } deriving (Show)

-- | A role within a group (from GroupRoleDataReply).
data GroupRoleInfo = GroupRoleInfo
  { griRoleId     :: !String   -- ^ Role UUID string
  , griName       :: !Text     -- ^ Role name
  , griTitle      :: !Text     -- ^ Role title
  , griDescription :: !Text    -- ^ Role description
  , griMemberCount :: !Int     -- ^ Number of members with this role
  } deriving (Show)

-- | A title within a group (from GroupTitlesReply).
data GroupTitleInfo = GroupTitleInfo
  { gtiRoleId   :: !String   -- ^ Role UUID that grants this title
  , gtiTitle    :: !Text     -- ^ Title string
  , gtiSelected :: !Bool     -- ^ Currently active title
  } deriving (Show)

-- | Context menu shown on right-click in 3D viewport.
data ContextMenuData = ContextMenuData
  { cmLocalID  :: !Word32
  , cmFullID   :: !LLUUID
  , cmName     :: !Text
  , cmObjType  :: !Text     -- ^ "Prim", "Mesh", "Sculpt", "Avatar"
  , cmMouseX   :: !Float    -- ^ Mouse position X (screen coords)
  , cmMouseY   :: !Float    -- ^ Mouse position Y (screen coords)
  , cmHoverHash :: !Word32  -- ^ G-buffer meshHash sampled at the right-click
                            --   point (0 = none); drives the gold outline
                            --   while the menu is open (2026-06-10 yeuph ask)
  , cmHoverSet :: ![Word32] -- ^ The REST of the selected thing's mesh hashes.
                            --   For an avatar: every attachment it wears, so the
                            --   outline glows the whole avi as one silhouette
                            --   instead of the single mesh under the cursor
                            --   (2026-09-13 yeuph gate). Empty for objects and
                            --   whenever the annotation tool is driving the pick.
  , cmHudState :: !Word8    -- ^ For a HUD right-click: the root prim's attach
                            --   point (soState), the stable key the position
                            --   lock + offsets use. 0 for non-HUD objects.
  , cmInWorld  :: !Bool     -- ^ A root object standing in the world (not an avatar,
                            --   not worn, not a HUD, not a child prim): set when the
                            --   menu opens. Gates "Attach to Skull".
  , cmOwnedBySelf :: !Bool  -- ^ The object is ours. False when the menu opens; the
                            --   ObjectPropertiesFamily reply the open asks for sets it
                            --   ('guiSetContextMenuOwned'). Gates "Attach to Skull".
  , cmCanCopy :: !Bool      -- ^ [STEP-A] We may copy it (owner mask PERM_COPY 0x8000), from
                            --   the same reply. False at open. Gates "Take Copy".
  , cmAttachList :: !Bool   -- ^ [STEP-A] "Attach..." opened the body-point list. False at open.
  , cmSelfAttach :: !(Maybe (Word32, LLUUID))
                            -- ^ [STEP-A] The click hit one of OUR worn attachments: its ROOT prim
                            --   (the one parented straight to our avatar), local + full id. Set when
                            --   the menu opens; Nothing for a body hit and for anyone else. Gates
                            --   the avatar menu's "Detach" / "Drop".
  } deriving (Show)

-- | A saved location bookmark.
data Landmark = Landmark
  { lmName     :: !Text     -- ^ User-assigned name
  , lmRegion   :: !Text     -- ^ Region name
  , lmX        :: !Float    -- ^ Local X coordinate
  , lmY        :: !Float    -- ^ Local Y coordinate
  , lmZ        :: !Float    -- ^ Local Z coordinate
  , lmCategory :: !Text     -- ^ Category/folder (empty = uncategorized)
  } deriving (Eq, Show, Read)

-- | SEARCH-TP (owner 12-13, "click the name ... then press teleport"): the Landmarks-panel row a click
-- selected. A server landmark by its inventory ITEM id (rows reorder and filter; the id does not);
-- an old local bookmark by value (the read-only file never changes in a session).
data LandmarkPick
  = PickServer !Text      -- ^ slItemId
  | PickOld !Landmark
  deriving (Eq, Show)

-- | Cached live population for one landmark region. Counts come from
-- MapItemReply/MAP_ITEM_AGENT_LOCATIONS, the same source the SL world map uses,
-- rather than from the viewer's draw-distance-limited nearby-avatar list.
data LandmarkPopulation = LandmarkPopulation
  { lmpCount      :: !(Maybe Int)      -- ^ Last live count; Nothing until a reply lands.
  , lmpUpdatedAt  :: !(Maybe UTCTime)  -- ^ Time of the last successful live reply.
  , lmpRefreshing :: !Bool             -- ^ A five-minute refresh is currently pending.
  } deriving (Show)

-- | Case-insensitive stable key shared by the network refresher and UI rows.
landmarkRegionKey :: Text -> Text
landmarkRegionKey = T.toCaseFold . T.strip

-- | One landmark from the ACCOUNT's Landmarks folder (Landmarks C1, 2026-11-04: the server
-- is the only source of the Landmarks panel, /goto, universal search and Ellie). Every
-- field is strict Text, so a value forced to WHNF is fully evaluated: the snapshot is
-- built on the render thread and read by other threads (Ellie, the population loop).
data ServerLandmark = ServerLandmark
  { slName     :: !Text          -- ^ Inventory item name
  , slDesc     :: !Text          -- ^ Item description as received (often "Region (x, y, z)")
  , slItemId   :: !Text          -- ^ Inventory item UUID
  , slAssetId  :: !Text          -- ^ Landmark asset UUID (TeleportLandmarkRequest's LandmarkID)
  , slCategory :: !Text          -- ^ Sub-folder of Landmarks it sits in ("" = top level)
  , slRegion   :: !(Maybe Text)  -- ^ Region name: Nothing until the asset is read (P4)
  } deriving (Eq, Show)

-- | The panel's view of the account's Landmarks folder, derived from invNodes.
data ServerLandmarks = ServerLandmarks
  { slmFolder     :: !(Maybe String)  -- ^ The Landmarks folder (type 3 directly under the root); Nothing = not known yet
  , slmSubfolders :: ![String]        -- ^ Its sub-folders known so far (any depth)
  , slmRows       :: ![ServerLandmark]  -- ^ Every landmark item in that subtree, ordered by (category, name, item id)
  } deriving (Eq, Show)

emptyServerLandmarks :: ServerLandmarks
emptyServerLandmarks = ServerLandmarks Nothing [] []

-- | Folder type_default / asset type of a landmark.
landmarksFolderType :: Int
landmarksFolderType = 3

-- | Pure: the account's Landmarks folder and its landmark items, from the inventory tree.
-- Only the folder DIRECTLY under the inventory root counts (the Library has folders too).
-- Sub-folders are walked with a visited set (invNodes is a graph, not a guaranteed tree);
-- an item's category is the name of the first-level sub-folder it sits under.
-- Link records (asset type 24) are not followed in C1.
serverLandmarksFrom :: String -> Map.Map String [InvEntry] -> ServerLandmarks
serverLandmarksFrom rootId nodes =
  case [ fid | InvEntryFolder _ fid t <- Map.findWithDefault [] rootId nodes, t == landmarksFolderType ] of
    [] -> emptyServerLandmarks
    (lmFolder : _) ->
      let top = Map.findWithDefault [] lmFolder nodes
          subs = [ (T.pack nm, fid) | InvEntryFolder nm fid _ <- top, fid /= lmFolder ]
          (visitedAll, subRows) = foldl walkTop (Set.singleton lmFolder, []) subs
          walkTop (seen, acc) (cat, fid)
            | Set.member fid seen = (seen, acc)
            | otherwise = let (seen', rows) = walk cat (Set.insert fid seen) [fid] []
                          in (seen', acc ++ rows)
          walk _ seen [] acc = (seen, acc)
          walk cat seen (f : rest) acc =
            let kids = Map.findWithDefault [] f nodes
                deeper = [ c | InvEntryFolder _ c _ <- kids, Set.notMember c seen ]
                seen' = foldr Set.insert seen deeper
            in walk cat seen' (rest ++ deeper) (acc ++ [ row cat e | e <- kids, isLandmarkItem e ])
          topRows = [ row "" e | e <- top, isLandmarkItem e ]
          rows = dedupe (topRows ++ subRows)
      in ServerLandmarks
           { slmFolder = Just lmFolder
           , slmSubfolders = Set.toAscList (Set.delete lmFolder visitedAll)
           , slmRows = sortOnKey rowKey rows
           }
  where
    isLandmarkItem e = case e of
      InvEntryItem{ieAssetType = t} -> t == landmarksFolderType
      _ -> False
    row cat e = ServerLandmark
      { slName = T.pack (ieName e)
      , slDesc = T.pack (ieDesc e)
      , slItemId = T.pack (ieItemId e)
      , slAssetId = T.pack (ieAssetId e)
      , slCategory = cat
      , slRegion = Nothing
      }
    dedupe = go Set.empty
      where go _ [] = []
            go seen (r : rs) | Set.member (slItemId r) seen = go seen rs
                             | otherwise = r : go (Set.insert (slItemId r) seen) rs
    rowKey r = (T.toCaseFold (slCategory r), T.toCaseFold (slName r), slItemId r)
    sortOnKey k = map snd . Map.toAscList . Map.fromList . map (\r -> (k r, r))

-- | Case-insensitive name/description filter shared by the panel, /goto and universal search.
serverLandmarkMatches :: Text -> ServerLandmark -> Bool
serverLandmarkMatches needle r =
  let n = T.toCaseFold (T.strip needle)
  in T.null n || n `T.isInfixOf` T.toCaseFold (slName r) || n `T.isInfixOf` T.toCaseFold (slDesc r)

-- | c4 (lane-BUG 2026-11-23): a landmark row removed to Trash hides at the click, for at most this
-- long. A refused move must never hide a landmark that still exists, so after the cap the row comes
-- back ('landmarkHiddenStep') and one visible line says the remove did not happen.
landmarkHideSecs :: Double
landmarkHideSecs = 60
{-# INLINE landmarkHideSecs #-}

-- | The Landmarks panel rows minus those hidden (item id -> monotonic click time) less than
-- 'landmarkHideSecs' ago.
visibleLandmarkRows :: Double -> Map.Map Text Double -> [ServerLandmark] -> [ServerLandmark]
visibleLandmarkRows now hidden
  | Map.null hidden = id
  | otherwise = filter (\r -> maybe True (\t -> now - t >= landmarkHideSecs) (Map.lookup (slItemId r) hidden))
{-# INLINE visibleLandmarkRows #-}

-- | One step of the hidden set against the server list: (ids still hidden, rows that come back).
-- An id the list no longer holds is pruned (the move happened); an id the list still holds after
-- 'landmarkHideSecs' comes back (the move did not happen).
landmarkHiddenStep :: Double -> Map.Map Text Double -> [ServerLandmark] -> (Map.Map Text Double, [ServerLandmark])
landmarkHiddenStep now hidden rows = (kept, back)
  where
    listed = Map.fromList [ (slItemId r, r) | r <- rows ]
    expired t = now - t >= landmarkHideSecs
    kept = Map.filterWithKey (\i t -> Map.member i listed && not (expired t)) hidden
    back = [ r | (i, t) <- Map.toList hidden, expired t, Just r <- [Map.lookup i listed] ]
{-# INLINE landmarkHiddenStep #-}

-- | The visible line for a removed row that came back.
landmarkComebackLine :: ServerLandmark -> String
landmarkComebackLine r = "Couldn't remove '" ++ T.unpack (slName r) ++ "': it's still in your Landmarks."
{-# INLINE landmarkComebackLine #-}

-- | Drop the one-step Undo when it names a row that came back (the item did not move).
clearUndoFor :: (e -> Text) -> [Text] -> Maybe (e, p) -> Maybe (e, p)
clearUndoFor idOf ids undo = case undo of
  Just (e, _) | idOf e `elem` ids -> Nothing
  _ -> undo
{-# INLINE clearUndoFor #-}

-- | c4: the rename decision shared by OK (13027) and Enter in the rename box (TextChanged 13058):
-- (live box text, invRenaming) -> (item / folder id, isFolder, new name). The live text when it has
-- any, else the stored name (the Enter path); an empty name sends nothing.
renameToSend :: Text -> Maybe (String, Text, Bool) -> Maybe (String, Bool, Text)
renameToSend liveBuf renaming = case renaming of
  Just (uuid, irName, isFolder)
    | let liveName = T.strip liveBuf
    , let newName = if T.null liveName then irName else liveName
    , not (T.null newName) -> Just (uuid, isFolder, newName)
  _ -> Nothing
{-# INLINE renameToSend #-}

-- | Re-derive 'gsServerLandmarks' when the inventory tree or its root changed (pointer
-- equality on the published map, like renderInventory's [INVPRE] memo). PIN class:
-- PIN_RENDER (called from handleInventoryEvents). The new snapshot is fully forced
-- BEFORE it is published, so no other thread ever forces one of its thunks.
refreshServerLandmarks :: GUIState -> InventoryState -> IO ()
refreshServerLandmarks gs inv = do
  nodes <- readIORef (invNodes inv)
  rootId <- uuidToString <$> readIORef (invRootFolderId inv)
  memo <- readIORef (gsServerLandmarksMemo gs)
  let same = case memo of
        Just (m, r) -> r == rootId && isTrue# (reallyUnsafePtrEquality# m nodes)
        Nothing -> False
  if same then pure () else do
    let snap = serverLandmarksFrom rootId nodes
        deep = foldr (\c a -> c `seq` a + 1) (0 :: Int)
        forced = foldr (\r acc -> r `seq` acc + 1) (0 :: Int) (slmRows snap)
                 + sum (map deep (slmSubfolders snap)) + maybe 0 deep (slmFolder snap)
    forced `seq` writeIORef (gsServerLandmarks gs) snap
    writeIORef (gsServerLandmarksMemo gs) (Just (nodes, rootId))

-- | Default landmark categories.
defaultCategories :: [Text]
defaultCategories = ["Home", "Shopping", "Clubs", "Explore", "Friends", "Work"]

-- | An entry in teleport history.
data TeleportEntry = TeleportEntry
  { teRegion   :: !Text     -- ^ Region name
  , teX        :: !Float    -- ^ Local X
  , teY        :: !Float    -- ^ Local Y
  , teZ        :: !Float    -- ^ Local Z
  , teTime     :: !Text     -- ^ "HH:MM" timestamp
  } deriving (Eq, Show)

-- | The teleport-history rows the Landmarks panel draws, in order: most recent first, filtered by the
-- history filter (region name, any case), at most 30. A row click (16300 + i) resolves against this
-- SAME list (SEARCH-TP 12-13; the click used to index the unfiltered list, so a filter picked the
-- wrong row). PIN FREE.
{-# INLINE tpHistoryShown #-}
tpHistoryShown :: Text -> Seq TeleportEntry -> [TeleportEntry]
tpHistoryShown search hist =
  take 30 [ te | te <- reverse (toList hist)
               , T.null needle || needle `T.isInfixOf` T.toLower (teRegion te) ]
  where needle = T.toLower search

-- | State for the Pay dialog.
data PayDialogData = PayDialogData
  { pdTargetUUID :: !LLUUID          -- ^ UUID of avatar or object to pay
  , pdTargetName :: !Text            -- ^ Display name
  , pdIsAvatar   :: !Bool            -- ^ True = avatar, False = object
  , pdAmount     :: !Text            -- ^ Text saved at the box's last Enter. Display only: Pay NEVER sends it (r2 P2)
  , pdButtons    :: ![Int]           -- ^ Quick-pay amounts shown (17010 + slot); a person: the standard five
  , pdAwaitingPrice :: !Bool         -- ^ An object whose FIRST PayPriceReply has not arrived: no box, no Pay, no buttons (P3)
  , pdShowAmount :: !Bool            -- ^ The custom amount box + Pay button are shown (False = PAY_HIDE, waiting, no reply)
  , pdPrefill    :: !(Maybe Text)    -- ^ Text the render thread FORCES into the box on its next frame, then clears
                                     --   (open: "" so the last payee's text never carries over, or /pay's amount)
  , pdReplyFill  :: !(Maybe Text)    -- ^ The object's default amount from its first reply: the render thread puts it in
                                     --   the box ONLY if the box is blank (P1), then clears it
  , pdPriceAsks  :: !Int             -- ^ RequestPayPrice sent for this window (object: 1 at open, 2 after the re-request)
  , pdAskedAt    :: !Double          -- ^ Monotonic seconds of the last RequestPayPrice
  , pdNoReply    :: !Bool            -- ^ Gave up: no reply after the re-request ("didn't send its pay amounts", P3)
  , pdAsk        :: !(Maybe Int)     -- ^ A quick amount above 'PayPrice.payAskAbove' waiting for its yes
  , pdShownPay   :: !(Maybe Int)     -- ^ The amount the Pay button showed on the last frame; Pay sends only this (P6)
  } deriving (Show)

-- | Info about a region on the world map grid.
data MapRegionInfo = MapRegionInfo
  { mriGridX   :: !Word16       -- ^ Grid X coordinate
  , mriGridY   :: !Word16       -- ^ Grid Y coordinate
  , mriName    :: !Text         -- ^ Region name
  , mriAccess  :: !Word8        -- ^ Access level (PG/Mature/Adult)
  , mriFlags   :: !Word32       -- ^ Region flags
  , mriAgents  :: !Word8        -- ^ Agent count
  } deriving (Show)

-- | Status of a map tile in the tile image cache. Ready = its ImGui id + its texture handle (to free it).
data MapTileEntry = MTEFetching | MTEReady !Word64 !Word64 | MTEFailed
  deriving (Eq)

-- | Profile picture (owner 09-27): image UUID -> fetch/decode/upload state. PPDecoded is filled by the
-- fetch worker (HTTP + J2K decode, off the render thread); renderProfile uploads it ON the render thread
-- (PanelSubmit runs there) and stores PPReady (ImGui texture id, w, h). Never freed, like map tiles:
-- bounded by the distinct profiles viewed in a session (one ~256 px texture each).
data ProfilePic = PPFetching | PPDecoded !Int !Int !(ForeignPtr Word8) | PPReady !Word64 !Int !Int | PPFailed

-- | A teleport to a region known only by name, waiting for the map's answer (rules: Viewer.GUI.MapTeleport).
data MapWish = MapWish
  { mwRegion  :: !Text
  , mwX       :: !Float
  , mwY       :: !Float
  , mwZ       :: !Float
  , mwAskedAt :: !Double   -- ^ monotonic seconds when it was asked for
  , mwAsks    :: !Int      -- ^ how often the map was asked
  } deriving (Eq, Show)

-- | Where the wish goes: region name, x, y, z.
mapWishPlace :: MapWish -> (Text, Float, Float, Float)
mapWishPlace w = (mwRegion w, mwX w, mwY w, mwZ w)

-- | State for the world map panel.
data WorldMapState = WorldMapState
  { wmsRegions    :: !(IORef (Map.Map (Word16, Word16) MapRegionInfo))  -- ^ Known regions
  , wmsCenterX    :: !(IORef Int)     -- ^ Map center grid X
  , wmsCenterY    :: !(IORef Int)     -- ^ Map center grid Y
  , wmsSearchText :: !(IORef Text)    -- ^ Region name search text
  , wmsZoom       :: !(IORef Int)     -- ^ Zoom level (pixels per region): 8, 16, 32, 64
  , wmsLastFetch  :: !(IORef (Int, Int, Int, Int))  -- ^ Last fetched range (minX,maxX,minY,maxY)
  , wmsNeedsFetch :: !(IORef Bool)    -- ^ True when map blocks need to be re-requested
  , wmsPendingSearch :: !(IORef (Maybe Text))  -- ^ Pending server-side search to auto-center on result
  , wmsPendingTeleport :: !(IORef (Maybe MapWish))
    -- ^ A teleport waiting for the map to say where its region is. Changed only through Viewer.GUI.MapTeleport.
  , wmsOurGridX   :: !(IORef Int)     -- ^ Our current grid X (updated each render)
  , wmsOurGridY   :: !(IORef Int)     -- ^ Our current grid Y (updated each render)
  , wmsTileCache  :: !(IORef (Map.Map (Int, Int, Int) MapTileEntry))
    -- ^ Tile image cache: (tileX, tileY, apiZoom) -> tile status
  , wmsTileFetcher :: !(IORef (Int -> Int -> Int -> IO ()))
    -- ^ Callback to fetch a tile: (tileX, tileY, apiZoom) -> async download
  , wmsTileView   :: !(IORef (Int, Int, Int, Int, Int))
    -- ^ Tiles drawn last: (minX, maxX, minY, maxY, apiZoom). worldMapTrimTiles never frees these.
  , wmsTileRetire :: !(IORef [Word64])
    -- ^ Textures of tiles that left the cache; the render thread destroys them.
  , wmsLandmarkPopulations :: !(IORef (Map.Map Text LandmarkPopulation))
    -- ^ Landmark ASSET id (slAssetId, as received) -> the last live population of its region
    --   (Landmarks P4, 2026-12-17; it was keyed by region name, which a server landmark never had,
    --   so no count was ever shown). Written by the population loop, read by the Landmarks panel.
  , wmsLandmarkPopInFlight :: !(IORef (Maybe (Text, Word16, Word16, Int, Bool)))
    -- ^ Sequential MapItem request: (grid key "x,y", grid X/Y, accumulated count,
    --   saw a matching reply). One-at-a-time is intentional because the reply
    --   protocol carries no request id or region handle.
  , wmsLandmarkPopLastRefresh :: !(IORef (Maybe UTCTime))
    -- ^ Completion time of the last five-minute refresh pass.
  , wmsLandmarkPopRefreshActive :: !(IORef Bool)
    -- ^ Prevents overlapping refresh passes while the panel remains open.
  , wmsCanvasSize :: !(IORef (Float, Float))
    -- ^ G5 M1: the map canvas drawn last frame (px); the double-click handler converts with it.
  , wmsBlockFetcher :: !(IORef (Word16 -> Word16 -> Word16 -> Word16 -> IO ()))
    -- ^ G5 M2/M3: MapBlockRequest for a grid range (minX maxX minY maxY); wired in main.
  , wmsSearchNote :: !(IORef Text)
    -- ^ G5 M5: what the last search came to, shown beside the Search button ("" = nothing yet).
  , wmsSearchStarted :: !(IORef Double)
    -- ^ G5 M5: monotonic time the pending grid search was sent (its timeout clock).
  , wmsFoundRegion :: !(IORef (Maybe (Int, Int)))
    -- ^ G5 M5: grid of the region the last search found (outlined in gold on the map).
  , wmsCentreOnSelf :: !(IORef Bool)
    -- ^ G5 M5b: True = the next render centres the map on OUR region (set when the map opens).
    --   Any explicit target ('worldMapCentreOn': a search hit, "Show on map") clears it, so the view
    --   follows the last explicit target and nothing snaps it back to our region.
  , wmsTargetPos :: !(IORef (Maybe (Float, Float)))
    -- ^ G5 M5b: a region-local (x, y) inside 'wmsFoundRegion', drawn as a gold dot ('worldMapShowAt').
  }

newWorldMapState :: IO WorldMapState
newWorldMapState = do
  regions <- newIORef Map.empty
  cx <- newIORef 1000  -- default center (will be overwritten by current region)
  cy <- newIORef 1000
  zoom <- newIORef 64   -- G5 M3: 64 px per region (names readable, one sharp tile per region)
  lastFetch <- newIORef (0, 0, 0, 0)
  needsFetch <- newIORef False
  searchRef <- newIORef T.empty
  pendingRef <- newIORef Nothing
  pendingTpRef <- newIORef Nothing
  ourGXRef <- newIORef 1000
  ourGYRef <- newIORef 1000
  tileCacheRef <- newIORef Map.empty
  tileFetcherRef <- newIORef (\_ _ _ -> return ())  -- no-op until wired up
  landmarkPopsRef <- newIORef Map.empty
  landmarkPopInFlightRef <- newIORef Nothing
  landmarkPopLastRefreshRef <- newIORef Nothing
  landmarkPopRefreshActiveRef <- newIORef False
  canvasRef <- newIORef (500, 500)
  blockFetcherRef <- newIORef (\_ _ _ _ -> return ())  -- no-op until wired up
  searchNoteRef <- newIORef T.empty
  searchStartedRef <- newIORef 0
  foundRegionRef <- newIORef Nothing
  centreOnSelfRef <- newIORef True
  targetPosRef <- newIORef Nothing
  tileViewRef <- newIORef (0, -1, 0, -1, 0)
  tileRetireRef <- newIORef []
  return WorldMapState
    { wmsRegions = regions
    , wmsCenterX = cx
    , wmsCenterY = cy
    , wmsSearchText = searchRef
    , wmsZoom = zoom
    , wmsLastFetch = lastFetch
    , wmsNeedsFetch = needsFetch
    , wmsPendingSearch = pendingRef
    , wmsPendingTeleport = pendingTpRef
    , wmsOurGridX = ourGXRef
    , wmsOurGridY = ourGYRef
    , wmsTileCache = tileCacheRef
    , wmsTileFetcher = tileFetcherRef
    , wmsTileView = tileViewRef
    , wmsTileRetire = tileRetireRef
    , wmsLandmarkPopulations = landmarkPopsRef
    , wmsLandmarkPopInFlight = landmarkPopInFlightRef
    , wmsLandmarkPopLastRefresh = landmarkPopLastRefreshRef
    , wmsLandmarkPopRefreshActive = landmarkPopRefreshActiveRef
    , wmsCanvasSize = canvasRef
    , wmsBlockFetcher = blockFetcherRef
    , wmsSearchNote = searchNoteRef
    , wmsSearchStarted = searchStartedRef
    , wmsFoundRegion = foundRegionRef
    , wmsCentreOnSelf = centreOnSelfRef
    , wmsTargetPos = targetPosRef
    }

-- | c5 (lane-BUG 2026-11-23): a teleport by region name lands only on an EXACT name (any case, outer
-- spaces ignored: the same key as teleportRegionAction). "/tp Dore" used to land in the first region
-- whose name CONTAINED "Dore". Names that only contain the text are suggestions, never a TP.
data RegionPick a = RegionExact a | RegionSuggest [a] | RegionNone

{-# INLINE pickRegionByName #-}
pickRegionByName :: Text -> (a -> Text) -> [a] -> RegionPick a
pickRegionByName query nameOf xs
  | T.null q = RegionNone
  | otherwise = case filter ((== q) . key . nameOf) xs of
      x : _ -> RegionExact x
      [] -> case filter ((q `T.isInfixOf`) . key . nameOf) xs of
              [] -> RegionNone
              ms -> RegionSuggest ms
  where
    key = T.toCaseFold . T.strip
    q = key query

-- | Map search (it only centres the map, never teleports): the exact name first, else the first
-- name containing the text, as before.
{-# INLINE pickRegionForMap #-}
pickRegionForMap :: Text -> (a -> Text) -> [a] -> Maybe a
pickRegionForMap query nameOf xs = case pickRegionByName query nameOf xs of
  RegionExact x -> Just x
  RegionSuggest (x : _) -> Just x
  _ -> Nothing

-- | The line a TP by name shows when no region matched exactly (up to 3 suggestions).
{-# INLINE didYouMeanLine #-}
didYouMeanLine :: Text -> [Text] -> String
didYouMeanLine query names =
  "[Teleport] '" ++ T.unpack query ++ "' didn't match a region name exactly, so I'm not teleporting. "
    ++ "Did you mean: " ++ intercalate ", " (map T.unpack (take 3 (nub names))) ++ "?"

-- | A group notice received via IM dialog 32.
data GroupNotice = GroupNotice
  { gnGroupId   :: !BS.ByteString   -- ^ Group UUID (raw 16 bytes)
  , gnGroupName :: !Text            -- ^ Group display name
  , gnSender    :: !Text            -- ^ Sender name
  , gnSubject   :: !Text            -- ^ Notice subject line
  , gnBody      :: !Text            -- ^ Notice body text
  , gnTime      :: !Text            -- ^ "HH:MM" timestamp
  , gnNoticeId  :: !BS.ByteString   -- ^ Notice id (16 raw bytes) from GroupNoticesListReply; empty when
                                    --   unknown (a live dialog-32 notice). Only rows with an id get "Read".
  } deriving (Show)

-- | An outfit from the old local outfits.txt (snapshot of worn item IDs +
-- names). Read once at startup, only to copy it to the account's My Outfits
-- (the once-per-account import); outfits live on the server ('ServerOutfit').
data SavedOutfit = SavedOutfit
  { soName  :: !Text                     -- ^ Outfit name
  , soItems :: ![(String, String, Int)]  -- ^ [(itemId, itemName, assetType)]
  } deriving (Show)

-- | One outfit on the server: a folder of type 47 directly under My Outfits,
-- holding links to the real items. The link count is known once that folder
-- has been read (Nothing before).
data ServerOutfit = ServerOutfit
  { srvFolderId :: !String
  , srvName     :: !Text
  , srvLinks    :: !(Maybe Int)
  } deriving (Eq, Show)

data ScriptDialogData = ScriptDialogData
  { sdObjectID   :: !BS.ByteString  -- ^ raw 16-byte UUID
  , sdObjectName :: !Text
  , sdMessage    :: !Text
  , sdChannel    :: !Int
  , sdButtons    :: ![Text]
  } deriving (Show)

-- | Corner dock slots: top-left, bottom-left, top-right, bottom-right
data DockSlot = DockTL | DockBL | DockTR | DockBR
  deriving (Show, Read, Eq, Ord)

-- | Dock layout: which panel is in each slot, and per-slot width overrides
--
-- (B) 2026-11-05: a slot's width is a SHARE of the window, not a px count ('dockSlotWidthPx').
-- Yeuph: "keep sensible ratios between screen resolutions; 700 of 1136 is the wrong side of sensible".
data DockLayout = DockLayout
  { dlSlots      :: !(Map.Map DockSlot Text)   -- slot → panel name
  , dlSlotShares :: !(Map.Map DockSlot Float)   -- per-slot width override, as a share of the window width
  }

emptyDockLayout :: DockLayout
emptyDockLayout = DockLayout Map.empty Map.empty

-- | One-shot native ImGui placement request.  Command-surface workers may
-- enqueue these from outside the render loop; renderAllPanels atomically drains
-- them into UICmds on the next frame, where ImGui's real dock tree is available.
data PanelPlacementRequest
  = RequestPanelDock !Text !DockSlot !Bool  -- ^ panel, slot, sensible-default flag
  | RequestPanelFloat !Text
  deriving (Show, Eq)

-- | A profile pick (from AvatarPicksReply / AvatarClassifiedReply).
data ProfilePick = ProfilePick
  { ppPickId    :: !String       -- ^ Pick UUID string
  , ppName      :: !Text         -- ^ Pick title
  , ppDesc      :: !Text         -- ^ Pick description text
  , ppSimName   :: !Text         -- ^ Sim/region name
  , ppPosGlobal :: !(Float, Float, Float)  -- ^ Global position
  } deriving (Show)

-- | Nearby panel distance filter modes.
data NearbyFilterMode
  = NearbyAll             -- ^ Show all nearby avatars
  | NearbyClose           -- ^ Within 20m
  | NearbyMedium          -- ^ Within 50m
  | NearbyFar             -- ^ Beyond 50m
  deriving (Show, Eq)

-- | Active tab in the unified search panel.
data SearchTab = SearchPeople | SearchGroups | SearchPlaces | SearchEvents
  deriving (Show, Eq, Enum)

-- | State for the unified search panel (tab selection + maturity filter).
data UnifiedSearchState = UnifiedSearchState
  { ussActiveTab  :: !(IORef SearchTab)    -- ^ Currently selected tab
  , ussSelectTab  :: !(IORef (Maybe SearchTab))   -- ^ Tab to bring forward in the next frame (one shot; ImGui owns the selection otherwise)
  , ussFilterG    :: !(IORef Bool)         -- ^ Show General results
  , ussFilterM    :: !(IORef Bool)         -- ^ Show Mature results
  , ussFilterA    :: !(IORef Bool)         -- ^ Show Adult results
  }

newUnifiedSearchState :: IO UnifiedSearchState
newUnifiedSearchState = do
  tab <- newIORef SearchPeople
  selectTab <- newIORef Nothing
  fG  <- newIORef True
  fM  <- newIORef True
  fA  <- newIORef False
  return UnifiedSearchState
    { ussActiveTab = tab
    , ussSelectTab = selectTab
    , ussFilterG   = fG
    , ussFilterM   = fM
    , ussFilterA   = fA
    }

-- | State for the DJ panel ("DJ Mode" dock). Phase 1a: server-poll now-playing +
-- listeners, derived zero-config from the parcel Music URL. (dj-panel 2026-06-21)
data DJState = DJState
  { djNowPlaying :: !(IORef Text)   -- ^ current track title from stream stats ("" = unknown)
  , djListeners  :: !(IORef Int)    -- ^ current listeners (-1 = unknown)
  , djPeak       :: !(IORef Int)    -- ^ peak listeners (-1 = unknown)
  , djBitrate    :: !(IORef Int)    -- ^ stream bitrate kbps (-1 = unknown)
  , djStatsOk    :: !(IORef Bool)   -- ^ True if the last poll returned usable stats
  , djStatsUrl   :: !(IORef Text)   -- ^ the stats endpoint that worked (display/debug)
  , djLastPoll   :: !(IORef Int)    -- ^ frame marker of last poll (throttle)
  , djPolling    :: !(IORef Bool)   -- ^ in-flight guard (avoid overlapping polls)
  , djLastUrl    :: !(IORef Text)   -- ^ parcel Music URL the current stats are for (reset on change)
  -- Phase 1b: announce
  , djAnnounceOptIn :: !(IORef Bool) -- ^ opt-in to broadcast now-playing (copyright: default OFF)
  , djAnnounceShout :: !(IORef Bool) -- ^ True = shout (30m), False = say (20m)
  -- "On Air" tab: track history (newest first, capped) — titles seen as they change
  , djTrackHistory :: !(IORef [Text])
  -- On Air visualizer: latest FFT spectrum bands (0..1, from the audio worker)
  -- + whether we've told the worker to compute it (tracks panel open/close).
  , djSpectrum   :: !(IORef [Float])
  , djSpecOn     :: !(IORef Bool)
  -- Live ICY metadata, read off the audio stream itself by the audio worker
  -- (Audio.Icy) rather than polled from a stats page. This is the source that
  -- actually works at clubs: it needs no side endpoint and updates the instant
  -- the track changes. 'djIcyOk' says the current stream really is sending it,
  -- which is what makes ICY outrank the stats poller for the title/bitrate.
  , djStation    :: !(IORef Text)   -- ^ icy-name — the station's own name
  , djGenre      :: !(IORef Text)   -- ^ icy-genre
  , djStationUrl :: !(IORef Text)   -- ^ icy-url — the station's home page
  , djIcyOk      :: !(IORef Bool)   -- ^ this stream is delivering in-band metadata
  , djIcyUrl     :: !(IORef Text)   -- ^ parcel Music URL the ICY fields belong to
  -- Local "now playing" line in nearby chat. Default ON: it is the whole point
  -- of knowing the title. Unlike 'djAnnounceOptIn' this is LOCAL ONLY — nothing
  -- is sent to the region, so there is no copyright/etiquette reason to gate it.
  , djChatNotify   :: !(IORef Bool)
  , djLastNotified :: !(IORef Text)      -- ^ last title put in chat (never repeat)
  , djLastNotifyAt :: !(IORef UTCTime)   -- ^ when, for the rate gate
  }

newDJState :: IO DJState
newDJState = do
  np  <- newIORef T.empty
  lis <- newIORef (-1)
  pk  <- newIORef (-1)
  br  <- newIORef (-1)
  ok  <- newIORef False
  su  <- newIORef T.empty
  lp  <- newIORef 0
  pol <- newIORef False
  lu  <- newIORef T.empty
  optIn <- newIORef False
  shout <- newIORef False
  hist  <- newIORef []
  spec  <- newIORef (replicate 24 0)  -- matches specBands / SPEC_BANDS
  specOn <- newIORef False
  station <- newIORef T.empty
  genre   <- newIORef T.empty
  stUrl   <- newIORef T.empty
  icyOk   <- newIORef False
  icyUrl  <- newIORef T.empty
  chatNotify <- newIORef True         -- default ON (opt-OUT), per the ship rule
  lastNotified <- newIORef T.empty
  -- Epoch start, so the very first track of the session is never rate-gated.
  lastNotifyAt <- newIORef (UTCTime (ModifiedJulianDay 0) 0)
  return DJState
    { djNowPlaying = np, djListeners = lis, djPeak = pk, djBitrate = br
    , djStatsOk = ok, djStatsUrl = su, djLastPoll = lp, djPolling = pol, djLastUrl = lu
    , djAnnounceOptIn = optIn, djAnnounceShout = shout, djTrackHistory = hist
    , djSpectrum = spec, djSpecOn = specOn
    , djStation = station, djGenre = genre, djStationUrl = stUrl
    , djIcyOk = icyOk, djIcyUrl = icyUrl
    , djChatNotify = chatNotify, djLastNotified = lastNotified
    , djLastNotifyAt = lastNotifyAt }

data GUIState = GUIState
  { gsConsoleLog   :: !(IORef (Seq LogEntry))
  , gsChatMessages :: !(IORef (Seq ChatMessage))
  , gsFriends      :: !(IORef (Map.Map String FriendInfo))
  , gsNearby       :: !(IORef [NearbyAvatar])
  , gsNearbyYouIdx :: !(IORef Int)
  , gsNearbyRows   :: !(IORef [Text])
    -- ^ avatar UUID on each DISPLAY row of the Nearby panel (row 0 first), written by renderNearby;
    -- the row buttons are numbered by display row and the clicks look the avatar up here (A9).
  , gsPanelOpen    :: !(IORef (Map.Map Text Bool))
  , gsChatInput    :: !(IORef Text)
  , gsConsoleScrollBottom :: !(IORef Bool)
  , gsChatScrollBottom    :: !(IORef Bool)
  , gsDerendered :: !(IORef (Set.Set Word32))  -- ^ LocalIDs hidden from rendering
  , gsPickedObject :: !(IORef (Maybe PickedObject))  -- ^ Last clicked object
  , gsDrawDistance :: !(IORef Float)           -- ^ Draw distance in meters
  , camWallKnobsRef :: !(IORef CameraWallKnobs)
  , camWallConfigStampRef :: !(IORef (Maybe UTCTime))
  , camWallConfigDirtyRef :: !(IORef (Maybe UTCTime))
  -- ADVANCED GRAPHICS > SHADOWS (2026-09-14): shadow caster distances, same
  -- live-ref / stamp / debounced-dirty triple as the collision-camera knobs above.
  , gfxKnobsRef :: !(IORef GraphicsKnobs)
  , gfxConfigStampRef :: !(IORef (Maybe UTCTime))
  , gfxConfigDirtyRef :: !(IORef (Maybe UTCTime))
  , gsConsoleFilter :: !(IORef LogLevel)      -- ^ Minimum log level to display
  , gsIMSessions  :: !(IORef (Map.Map BS.ByteString IMSession))  -- ^ IM conversations keyed by partner UUID bytes
  , gsActiveIMTab :: !(IORef (Maybe BS.ByteString))              -- ^ Currently selected IM tab (partner UUID bytes)
  , gsIMTabForceSelect :: !(IORef Bool)                          -- ^ One-shot: force ImGui to select gsActiveIMTab
  , gsIMSlots :: !(IORef (Map.Map BS.ByteString Int))            -- ^ [IM-WHOSE] conversation -> the slot of its tab and buttons; never given to another one
  , gsIMClearAsk :: !(IORef (Maybe BS.ByteString))               -- ^ [IM-WHOSE] the conversation whose "Clear" waits for a yes
  , gsNameCache   :: !(IORef (Map.Map String String))            -- ^ UUID string → display name cache
  , gsGroupNameCache :: !(IORef (Map.Map String String))         -- ^ Group UUID string → name (UUIDGroupNameReply; any group, not only ours)
  , gsNameLookupsSent :: !(IORef (Set.Set String))               -- ^ Name lookups already sent this session (Viewer.NameLookup.lookupKey): once per UUID
  , gsBalanceKnown :: !(IORef Bool) -- MoneyBalanceReply observed in this session
  , gsBalance     :: !(IORef Int)                                -- ^ L$ balance
  , gsScriptDialog :: !(IORef (Maybe ScriptDialogData))         -- ^ Active script dialog popup
  , gsLoadURLPrompt :: !(IORef (Maybe ScriptPrompts.LoadURLMsg))  -- ^ A script's llLoadURL offer (UDP thread writes it forced; render reads)
  , gsScriptTpPrompt :: !(IORef (Maybe ScriptPrompts.ScriptTeleportMsg))  -- ^ A script's llMapDestination offer (PIN_SOLE_FORCER(gsScriptTpPrompt) = the UDP thread; render reads forced POD)
  , gsScriptTpReplaceWin :: !(IORef ScriptPrompts.ReplaceWindow)  -- ^ UDP thread only: unanswered llMapDestination offers replaced, per minute (spam shows in the log)
  , gsScriptBoxNew :: !(IORef (Map.Map Text (Float, (Float, Float), [UICmd], Int)))  -- ^ hs-render only: a script's window -> (UI scale, viewer window, content, frames its size was asked for)
  , gsTextBoxShownFor :: !(IORef (Maybe (BS.ByteString, Int, Text)))  -- ^ hs-render only: the llTextBox (object, channel, message) the input line was last cleared for
  , gsSimFPS      :: !(IORef Float)                             -- ^ Sim FPS from SimStats
  , gsPhysFPS     :: !(IORef Float)                             -- ^ Physics FPS from SimStats
  , gsTimeDilation :: !(IORef Float)                            -- ^ Time dilation (0-1) from SimStats
  , gsActiveScripts :: !(IORef Int)                             -- ^ Active script count from SimStats
  , gsActiveObjects :: !(IORef Int)                             -- ^ Active object count from SimStats
  , gsToasts       :: !(IORef [ToastNotification])             -- ^ Active toast notifications
  , gsRlvState     :: !(IORef (Maybe RLVStateData))            -- ^ RLV state, published by OpenGirl after init (Nothing = no checks)
  , gsNextToastId  :: !(IORef Word32)                          -- ^ Counter for unique toast IDs
  , gsNotifyHistory :: !(IORef (Seq (Text, Text, Text)))      -- ^ Notification history: (time, title, message)
  , gsPendingNotifs :: !(IORef [PendingNotification])          -- ^ Queue of actionable pending notifications
  , gsActiveModal   :: !(IORef (Maybe Word32))                 -- ^ pnId of notification shown as modal, or Nothing
  , gsProfile      :: !(IORef (Maybe AvatarProfile))           -- ^ Profile being viewed
  , gsMuted        :: !(IORef (Set.Set String))               -- ^ Everybody muted now: this PC's file and the account's list (what 'guiIsMuted' reads)
  , gsMutedHere    :: !(IORef (Set.Set String, Set.Set String)) -- ^ (muted on this PC = muted_avatars.txt, unmuted since the start)
  , gsBlockedByAccount :: !(IORef (Set.Set String))          -- ^ [KEEP-STORED] Of 'gsMuted', whom this account blocks itself: its list and the blocks made since the start
  , gsAway         :: !(IORef (Int, Double))                   -- ^ messages from while we were away not announced yet; when the last came
  , gsMuteToGrid   :: !(IORef (Bool -> String -> Text -> IO ()))  -- ^ Tell the grid: True = block, person, name ("" = unknown)
  , gsGroups       :: !(IORef [GroupInfo])                    -- ^ User's group list
  , gsParcelName   :: !(IORef Text)                          -- ^ Current parcel name
  , gsParcelDesc    :: !(IORef Text)                          -- ^ Current parcel description
  , gsParcelMusicURL :: !(IORef Text)                        -- ^ Current parcel music stream URL
  , gsParcelGeneral :: !(IORef ParcelGeneral)                -- ^ Owner/group/area/flags/sale/category from the last reply (Nothing = unknown)
  , gsObjectNames  :: !(IORef (Map.Map String Text))         -- ^ Object UUID string → name cache
  , gsContextMenu  :: !(IORef (Maybe ContextMenuData))      -- ^ Right-click context menu
  , gsInvContextMenu :: !(IORef (Maybe InvEntry))            -- ^ Inventory item context menu (alias)
  , gsFriendsSearch :: !(IORef Text)                        -- ^ Friends panel search filter
  , gsFriendsOnlineOnly :: !(IORef Bool)                    -- ^ Show only online friends
  , gsNearbySearch  :: !(IORef Text)                        -- ^ Nearby panel search filter
  , gsNearbySortMode :: !(IORef Int)                        -- ^ 0=Distance, 1=Name
  , gsChatFilter    :: !(IORef Int)                         -- ^ Chat type filter: 0=All, 1=Say, 2=Shout, 3=Whisper
  , gsChatSearch    :: !(IORef Text)                        -- ^ Chat text search filter
  , gsDerenderedNames :: !(IORef (Map.Map Word32 Text))     -- ^ LocalID → name for derendered objects
  , gsGroupsSearch   :: !(IORef Text)                      -- ^ Groups panel search filter
  , gsAboutOpen      :: !(IORef Bool)                      -- ^ Help > About dialog open
  , gsConsoleSearch  :: !(IORef Text)                      -- ^ Console text search filter
  , gsCommandsOpen   :: !(IORef Bool)                      -- ^ Help window open (tabs: Controls, Chat commands)
  , gsHelpTabRequest :: !(IORef (Maybe Int))               -- ^ select this Help tab on the next build (0 Controls, 1 Chat commands), then Nothing
  , gsCameraGuideOpen :: !(IORef Bool)                     -- ^ [CAMGUIDE] the camera guide window is open
  , gsCameraGuideShow :: !(IORef Bool)                     -- ^ [CAMGUIDE] its Show at launch tickbox (Viewer.GUI.CameraGuide)
  , gsFriendRemoveArm :: !(IORef (Maybe (String, UTCTime)))  -- ^ friend uuid whose Remove was clicked once, and when (a 2nd click within 5 s removes)
  , gsUnmutedAt :: !(IORef (Maybe UTCTime))                -- ^ [UNMUTE-ONE] when an Unmute button last freed somebody
  , gsUploadPanel    :: !UploadPanel                       -- ^ the window "Upload a model" (panel MeshUpload)
  , gsWorldSoundMuted :: !(IORef Bool)                    -- ^ World/positional sounds muted
  , gsParcelMusicMuted :: !(IORef Bool)                   -- ^ Parcel streaming music muted
  , gsEventSearch     :: !EventSearchState                -- ^ Event search panel state
  , gsPeopleSearch    :: !PeopleSearchState               -- ^ People search panel state
  , gsPlacesSearch    :: !PlacesSearchState               -- ^ Places search panel state
  , gsGroupSearchSt  :: !GroupSearchState                -- ^ Group search panel state
  , gsOldLocalBookmarks :: !(IORef [Landmark])            -- ^ READ-ONLY "Old local bookmarks" (the old dev-box file, read once if it exists; never written)
  , gsOldBookmarksOpen :: !(IORef Bool)                   -- ^ Landmarks panel: the old-bookmarks section expanded (starts collapsed)
  , gsOldBookmarksDrawn :: !(IORef [Landmark])            -- ^ Old-bookmark rows drawn last frame (a click resolves to the row drawn)
  , gsServerLandmarks :: !(IORef ServerLandmarks)         -- ^ The account's Landmarks folder, derived from invNodes (refreshServerLandmarks)
  , gsServerLandmarksMemo :: !(IORef (Maybe (Map.Map String [InvEntry], String)))  -- ^ (invNodes, root) the snapshot came from (render thread only)
  , gsInvOfferLog :: !(IORef [(String, String)])  -- ^ This session's inventory offers (item name, sender), newest first, max 200: the Received tab's best-effort "from"
  , gsLandmarkUndo :: !(IORef (Maybe (InvEntry, String)))  -- ^ Last landmark removed to Trash (entry, its old parent folder id): the one-step Undo
  , gsLandmarkHidden :: !(IORef (Map.Map Text Double))  -- ^ c4: landmark item id -> monotonic Remove click time (row hidden <= 60 s). PIN class: PIN_RENDER (handleInventoryEvents writes, renderLandmarks reads)
  , gsLandmarkCreateReq :: !(IORef [String])  -- ^ Landmark names to save HERE (/lm, LM+), sent by handleInventoryEvents
  , gsLandmarkRowsDrawn :: !(IORef [ServerLandmark])      -- ^ Server landmark rows drawn last frame (a click resolves to the row drawn)
  , gsLandmarkPick :: !(IORef (Maybe LandmarkPick))      -- ^ SEARCH-TP (12-13): the Landmarks row a click SELECTED; only Teleport (39903) goes there. PIN_RENDER
  , gsTPHistPick :: !(IORef (Maybe TeleportEntry))       -- ^ SEARCH-TP: the teleport-history row selected; only its Teleport (39904) goes there. PIN_RENDER
  , gsLandmarksWasOpen :: !(IORef Bool)                   -- ^ Landmarks panel open last frame: one folder fetch per OPEN, never per frame
  , gsCamPosCache     :: !(IORef (Float, Float, Float))   -- ^ Legacy name: cached predicted avatar position, before camera/eye offset
  , gsRegionNameCache :: !(IORef Text)                    -- ^ Cached region name
  , gsTeleportHistory :: !(IORef (Seq TeleportEntry))    -- ^ Recent teleport history
  , gsPayDialog      :: !(IORef (Maybe PayDialogData))   -- ^ Active pay dialog (Nothing = closed)
  , gsGroupNotices   :: !(IORef (Seq GroupNotice))       -- ^ Received group notices
  , gsNoticeSubject  :: !(IORef Text)                    -- ^ Notice compose: subject text
  , gsNoticeBody     :: !(IORef Text)                    -- ^ Notice compose: body text
  , gsNoticeSending  :: !(IORef Bool)                    -- ^ Notice compose dialog open
  , gsMinimapZoom    :: !(IORef Float)                   -- ^ Minimap zoom level (0.5-4.0, default 1.0)
  , gsMinimapLabels  :: !(IORef Bool)                    -- ^ Show avatar name labels on minimap
  , gsGroupMembers   :: !(IORef (Map.Map String [GroupMemberInfo]))  -- ^ groupId → member list
  , gsGroupMembersLoading :: !(IORef (Maybe String))    -- ^ groupId being loaded (Nothing = idle)
  , gsGroupProfile :: !(IORef (Maybe GroupProfileData))   -- ^ The last group profile that came in (Search shows it too)
  , gsGroupInfo    :: !(IORef GroupInfoView)              -- ^ PIN_RENDER: the Group Info window
  , gsGroupMembersFlat :: !(IORef [(String, Text)])    -- ^ Flat list of (agentIdStr, name) for button lookup
  , gsNoticeBodies   :: !(IORef GNB.NoticeBodies)        -- ^ Notice text: sent set, pending subjects, bodies by id
  , gsGroupNoticeRowIds :: !(IORef [(BS.ByteString, Text)]) -- ^ Per "Read" row (drawn order): (notice id, subject)
  , gsWorldMap       :: !WorldMapState                   -- ^ World map state
  , gsIMSearch       :: !(IORef Text)                    -- ^ IM message search filter
  , gsTPHistSearch   :: !(IORef Text)                    -- ^ Teleport history search filter
  , gsBusyMode      :: !(IORef Bool)                    -- ^ Busy mode (auto-respond to IMs)
  , gsBusyMessage   :: !(IORef Text)                    -- ^ Custom busy mode auto-response
  , gsBusyAnswered  :: !(IORef (Set.Set BS.ByteString)) -- ^ Who has had it since busy mode was switched
  , gsShowTimestamps :: !(IORef Bool)                   -- ^ Show timestamps in chat
  , gsToastDuration :: !(IORef Float)                   -- ^ Toast notification duration (seconds)
  , gsOurAgentId   :: !(IORef String)                   -- ^ Our own agent UUID string
  , gsOurAppearanceBytes :: !(IORef (Maybe [Word8]))    -- ^ Our avatar's visual params (from server)
  , gsProfileEditMode :: !(IORef Bool)                  -- ^ Profile edit mode active
  , gsProfileEditAbout :: !(IORef Text)                 -- ^ The About the edit started from (Save compares it with the one read now)
  , gsGroupRoles :: !(IORef (Map.Map String [GroupRoleInfo]))  -- ^ groupId → role list
  , gsGroupTitles :: !(IORef (Map.Map String [GroupTitleInfo]))  -- ^ groupId → title list
  , gsLastIMFrom :: !(IORef (Maybe (BS.ByteString, Text)))  -- ^ Last P2P IM sender: (partner key, name)
  , gsAwayMode  :: !(IORef Bool)                             -- ^ AFK/Away mode flag
  , gsChatLogEnabled :: !(IORef Bool)                        -- ^ Auto-log chat to file
  , gsRegionRestart :: !(IORef (Maybe UTCTime))              -- ^ Region restart deadline (Nothing = no restart)
  , gsAutoDeclineObjects :: !(IORef Bool)                    -- ^ Auto-decline scripted object inventory offers
  , gsAutoDeclineGroupInvites :: !(IORef Bool)               -- ^ Auto-decline group invitations
  , gsChatFontScale :: !(IORef Float)                        -- ^ Chat text size multiplier (1.0 = normal)
  , gsMaxBandwidth :: !(IORef Int)                           -- ^ Max UDP bandwidth (kbps)
  , gsSessionStart :: !UTCTime                               -- ^ Session start time for uptime display
  , gsParcelTraffic :: !(IORef Float)                        -- ^ Parcel traffic/dwell score
  , gsQuickPayAmounts :: !(IORef [Int])                      -- ^ Quick-pay presets (default [1,10,50,100])
  , gsFriendNotes :: !(IORef (Map.Map String Text))          -- ^ Per-friend notes stored locally
  , gsUniversalSearch :: !(IORef Text)                       -- ^ Universal search query text
  , gsCameraPresets :: !(IORef [(Text, Float, Float, Float)])  -- ^ Saved camera presets: [(name, x, y, z)]
  , gsOutfits :: !(IORef [SavedOutfit])                       -- ^ outfits.txt as read at startup: the one-time import's source only (never written)
  , gsOutfitRowIds :: !(IORef [ServerOutfit])                 -- ^ Outfits panel rows (drawn order), written by renderOutfits each frame: a row button's index resolves here
  , gsOutfitNameInput :: !(IORef Text)                       -- ^ Current outfit name input text
  , gsWatchlist :: !(IORef (Set.Set String))                  -- ^ Avatar UUIDs to watch for arrival/departure
  , gsFavorites :: !(IORef [Landmark])                        -- ^ Pinned landmarks for quick-access favorites bar
  , gsLastActivity :: !(IORef UTCTime)                        -- ^ Last user interaction time (for auto-AFK)
  , gsAutoAfkMinutes :: !(IORef Int)                          -- ^ Auto-AFK timeout in minutes (0=disabled)
  , gsDockLayout :: !(IORef DockLayout)                       -- ^ Corner docking layout
  , gsPanelPlacementRequests :: !(IORef [PanelPlacementRequest]) -- ^ one-shot native ImGui dock/float work
  -- ^ THE LAST CORNER RECT *FORCED* FOR EACH DOCKED PANEL, as (x,y,w,h) rounded to
  -- Int.  The slot rect is FORCED ONCE per geometry change, not every frame: forcing
  -- it every frame (SetWindowPosAlways/SetWindowSizeAlways) is what made a
  -- corner-docked panel impossible to drag, resize or move into another panel —
  -- yeuph, 2026-09-19 22:52: "I need to be able to drag it around ... if I try to
  -- resize it, it snaps back".  Re-forced when the slot assignment or the viewport
  -- changes; never while the owner is moving the window (Panels.renderAllPanels).
  , gsDockApplied :: !(IORef (Map.Map Text (Int, Int, Int, Int)))
  -- GUI-1 (2026-09-20): panels whose OWN default size has been forced once after a
  -- pull-out. Cleared when the panel is docked again, so a later pull-out re-applies.
  , gsFloatSizeApplied :: !(IORef (Map.Map Text Bool))
  -- K2b (2026-10-20): UI builds the Advanced Graphics panel has waited for the engine's work-area top
  -- before its first-use placement (bounded by StatusBar.workTopDeferLimit).
  , gsAdvGfxPlaceDeferred :: !(IORef Int)
  -- Backlog (a) (Envy GO 2026-12-08): the same K2b wait for Ellie, whose first-use spot is the
  -- centre of the work band; a startup-open Ellie would otherwise be centred against a top of 0.
  , gsElliePlaceDeferred :: !(IORef Int)
  -- Backlog (c) (Envy GO 2026-12-08): the same K2b wait for the Panels chrome. Its launch placement
  -- is now FirstUseEver and is never re-forced on a band change, so a first use with no saved spot
  -- must not be placed against a top of 0 (Panels.panelsChromeDock).
  , gsPanelsPlaceDeferred :: !(IORef Int)
  -- Backlog (c): set by guiTogglePanel "Panels". The next Panels build forces the column once
  -- (Always): the GUI-6 reopen rule, and the way back to the column for a floating Panels.
  , gsPanelsRelaunch :: !(IORef Bool)
  , gsLinkNumbers :: !(IORef LinkNumbers)                     -- ^ link -> the number of its button (Panels.numberLinks)
  -- ^ (sender name, sender UUID) per VISIBLE chat row, in render order: the name-button id is an
  -- index into the FILTERED, last-100 render window, so it cannot be used to
  -- index the raw gsChatMessages Seq. Doing exactly that is why clicking a name
  -- focused the wrong person or put the camera under the world (yeuph
  -- 2026-08-02).
  --
  -- The UUID half was added 2026-09-13: the click resolves by KEY when there is
  -- one and only falls back to the name match when there is not. The name half
  -- stays because it is what the fallback and every log line need.
  , gsRenderedChatSenders :: !(IORef [(Text, Text)])
  -- ^ Where to place the Profile window on its next open: the mouse position
  -- captured from the right-click that requested it, already clamped to stay
  -- on-screen. Nothing = leave the window where it is (user dragged it).
  , gsProfileSpawnAt :: !(IORef (Maybe (Float, Float)))
  -- ^ Last known viewport size, published by renderAllPanels so EVENT handlers
  -- (which never see PanelContext) can clamp popup positions to the screen.
  , gsWindowSize :: !(IORef (Float, Float))
  , gsChatOverlay :: !(IORef Bool)                            -- ^ Chat overlay mode enabled (compact bottom bar)
  , gsChatOverlayLines :: !(IORef Int)                        -- ^ Number of lines to show in chat overlay (default 8)
  , gsChatLastChannel :: !(IORef (Maybe Int))                 -- ^ [LINE-START] the channel "//text" goes to: the one typed last
  , gsChatLineRefused :: !(IORef Bool)                        -- ^ [LINE-START] the line just typed was answered, not sent: it goes back into its box
  , gsChatScrollLock :: !(IORef Bool)                         -- ^ Chat scroll lock: when True, new messages don't auto-scroll
  , gsChatNewSinceLock :: !(IORef Int)                        -- ^ Count of new messages since scroll lock was engaged
  , gsChatUnread :: !(IORef Int)                              -- ^ [CHAT-NEWS] others' lines that came while Chat was not on the screen
  -- Group chat (ChatterBox) session state
  , gsGroupChatSessions :: !(IORef (Map.Map BS.ByteString GroupChatSession))
  , gsGroupJoins :: !(IORef (Map.Map BS.ByteString GroupJoin))  -- ^ [IMC-3] groups whose chat we asked to join, or are in
  , gsGroupChatActiveTab :: !(IORef (Maybe BS.ByteString))   -- ^ Active group chat tab key
  , gsGroupChatTabForceSelect :: !(IORef Bool)              -- ^ One-shot: force ImGui to select the active group-chat tab (NAMED-1)
  , gsGroupChatSearch :: !(IORef Text)                       -- ^ Group chat search filter
  , gsGroupPeopleShown :: !(IORef Bool)                      -- ^ The Group Chat panel shows the list of people
    -- Social enhancements
  , gsProfilePicks :: !(IORef [ProfilePick])                  -- ^ Profile picks for currently viewed avatar
  , gsPickExpanded :: !(IORef (String, Set.Set String))       -- ^ Render thread: (avatar id, picks showing their full description)
  , gsPickMoreRowIds :: !(IORef [String])                     -- ^ Per "More"/"Less" button (drawn order): pick id
  , gsNearbyFilterMode :: !(IORef NearbyFilterMode)           -- ^ Nearby panel distance filter
    -- New panel state (wired from agent branches)
  , gsVoiceUI        :: !VoiceUIState                         -- ^ Voice panel UI state
  , gsBabyGridStats  :: !(IORef BabyGridPanelStats)           -- ^ BabyGrid P2P texture stats
  , gsPrefsSearch    :: !PrefsSearchState                     -- ^ Preferences panel search state
  , gsBuildState     :: !(IORef BuildState)                   -- ^ Build tools panel state
  , gsInvEnhanced    :: !InvEnhancedState                     -- ^ Enhanced inventory (drag-drop, multi-select)
  , gsEllie          :: !EllieState                           -- ^ Ellie v2 memory-only chat state
    -- Graphics engine settings (controlled via Preferences > Graphics)
  , gsSSAOEnabled       :: !(IORef Bool)                       -- ^ SSAO enabled (default: True)
  , gsSSAOQuality       :: !(IORef Int)                        -- ^ SSAO quality: 0=Low, 1=Med, 2=High
  , gsSharpMaps         :: !(IORef Int)                        -- ^ MAT S3 "Sharp material maps": 0=Auto (default), 1=On, 2=Off (Viewer.MapSharp)
  -- | Shadow map quality tier: 0=Low(1024), 1=Medium(2048), 2=High(4096), 3=Ultra(8192).
  -- Sentinel (-1) means "not resolved yet": no saved preference, so the value the
  -- engine is actually running (which OPENGIRL_SHADOW_RES may have seeded) wins and
  -- gets read back into here at startup. This is what keeps the slider honest instead
  -- of silently stomping an env-configured tier with the GUI default.
  , gsShadowQuality     :: !(IORef Int)
  , gsWaterQuality      :: !(IORef Int)                        -- ^ 1 = Standard, 2 = High (0 is kept for a cheaper water later)
  , gsShadowsOff        :: !(IORef (Maybe Bool))               -- ^ [SHADOWS-OFF] Nothing = default (on, never saved); Just = explicit
  , gsRTShadowsEnabled  :: !(IORef Bool)                       -- ^ RT shadows (default: False)
  , gsRTReflectionsEnabled :: !(IORef Bool)                    -- ^ RT reflections (default: False)
  , gsUpscaleEnabled    :: !(IORef Bool)                       -- ^ FSR upscale (default: False)
  , gsUpscaleSharpness  :: !(IORef Float)                      -- ^ Upscale sharpness 0.0-1.0 (default: 0.5)
  , gsRenderResolution  :: !(IORef RenderResolution)           -- ^ Native/1440p/1080p scene extent (default: Native)
  , gsWindowedMode      :: !(IORef Bool)                       -- ^ Actual HWND mode, synchronized at renderer-ready
  , gsLandmarksSplit    :: !(IORef Float)                      -- ^ Landmarks panel split ratio (0.0-1.0, fraction for saved locations)
  , gsUnifiedSearch    :: !UnifiedSearchState                  -- ^ Unified search panel state (tab + maturity filter)
  , gsSkyPreset       :: !(IORef Int)                          -- ^ Sky preset: 0=Auto (server), 1=Sunrise, 2=Midday, 3=Sunset, 4=Midnight
  , gsUiTheme         :: !(IORef Int)                          -- ^ UI color theme: 0=CaliGirl, 1=CottageGirl, 2=GothGirl (persisted to ui_theme.txt)
  , gsUiFrost         :: !(IORef Float) -- integer percent 0..20, default 10 (owner 12-05, alpha 5)
  , gsUiScale         :: !(IORef Float)                        -- ^ #10 user UI/text scale multiplier on the 1.5 baseline: {0.5,0.75,1,1.5,2}, default 1.0 (persisted to ui_scale.txt)
  , gsShowNameTags    :: !(IORef Bool)                         -- ^ #8 in-world avatar name tags, default True (default-ON); persisted in the main config
  , gsFaceCameraStanding :: !(IORef Bool)                      -- ^ Face the camera direction while standing (owner ruling 2026-09-24): default OFF; persisted (FaceCameraWhileStanding)
    -- Music player panel state
  , gsMusicVolume     :: !(IORef Float)                         -- ^ Music/parcel-stream volume 0.0-1.0 (default 0.5)
  , gsMasterVolume    :: !(IORef Float)                         -- ^ Master volume 0.0-1.0 — global gain over music + SFX (default 1.0)
  , gsSfxVolume       :: !(IORef Float)                         -- ^ Sound-effects (one-shot world sounds) volume 0.0-1.0 (default 0.8)
  , gsPrefsForceAudio :: !(IORef Bool)                          -- ^ One-shot: force the Preferences panel to the Audio tab (status-bar sound/music right-click)
  , gsUiViewportGeometry :: !(IORef (Map.Map T.Text (Float,Float,Float,Float,Float))) -- UI geometry change cache; never network state
  , gsPrefsActiveTab   :: !(IORef Int)                          -- ^ Active Preferences tab index 0-5 (NAMED-2)
  , gsPerfActiveTab    :: !(IORef Int)                          -- ^ Active Performance-panel tab index 0-2 (MISC-1)
  , gsPrefsCenteredOpen :: !(IORef Bool)                        -- ^ #7 (2026-09-12): Ctrl+P centered Preferences overlay, independent of the docked Preferences panel (kept OUT of gsPanelOpen so it never docks)
  , gsProfilePics :: !(IORef (Map.Map String ProfilePic))         -- ^ owner 09-27: profile picture cache (image UUID)
  , gsProfilePicFetch :: !(IORef (String -> IO ()))              -- ^ owner 09-27: fetch+decode an image UUID (wired in OpenGirl.hs; no-op under replay)
  , gsDebitAsk :: !(IORef (Maybe DebitAsk))                      -- ^ Grant was clicked on "take L$": waiting for the second yes
  , gsPayShown :: !(IORef (Map.Map Word32 PayShown))             -- ^ PIN_RENDER: the paying buttons on screen ('guiPayDrawn')
  , gsFriendSlots :: !(IORef (Map.Map String Int))              -- ^ friend uuid -> its buttons' slot; never given to another person
  , gsGroupJoinAsk :: !(IORef (Maybe GroupJoinAsk))             -- ^ A Join Group click waiting for the fee, then for the person's yes
  , gsGroupLeaveConfirm :: !(IORef (Maybe String))              -- ^ owner 09-27: group id awaiting the Leave confirm (Groups panel)
  , gsInvTrashConfirm :: !(IORef (Maybe Int))                   -- ^ 2026-11-10 (review F5): the SAME ref as the session's invTrashConfirm (OpenGirl.hs shares it), so WndProc's Esc can cancel the Empty Trash confirm
  , gsProfileAboutH :: !(IORef Float)                            -- ^ owner 09-27: Profile About pane height in px (HSplitter 16260)
  , gsSearchDetailW :: !(IORef Float)                            -- ^ G4 12-13: Search panel detail-pane reserve in px (VSplitter 16270; the list fills the rest)
  , gsPeopleDetailW :: !(IORef Float)                            -- ^ G4 12-13: People panel detail width in scale-1 px (kit splitter 16271; the list fills the rest)
  , gsToolbarCollapsed :: !(IORef Bool)                         -- ^ G2c 12-13: the bottom button bar is hidden to its small restore tab
  , gsLogoutConfirmOpen :: !(IORef Bool)                        -- ^ #5 (2026-09-12): "Are you sure you want to log out?" confirm, a small centered panel opened from the Escape GameMenu
  , gsMusicPlaying    :: !(IORef Bool)                          -- ^ Whether parcel music is currently streaming
  , gsMusicStopped    :: !(IORef Text)                          -- ^ The address the person pressed Stop on ("" = none); see Viewer.MusicSwitch
    -- Landmark editing
  , gsLandmarkRenaming :: !(IORef (Maybe Int))                  -- ^ Index of landmark being renamed (Nothing = not renaming)
  , gsLandmarkRenameText :: !(IORef Text)                       -- ^ Rename input text buffer
    -- Last focused panel (for Ctrl+W close)
  , gsLastFocusedPanel :: !(IORef (Maybe Text))                 -- ^ Name of last panel that received an event
    -- Annotation tool (replay-tool-class infrastructure; see Viewer.AnnotationTool)
  , gsAnnotation :: !Annot.AnnotationState                      -- ^ Mesh-pick annotation tool state
  , gsBroadcast :: !Broadcast.BroadcastUI
  , gsDJ :: !DJState                                            -- ^ DJ panel (DJ Mode dock) state
  , gsCamDefaults :: !(IORef CameraDefaults)                    -- ^ Third-person camera-default framing prefs (Preferences > Graphics; persisted to camera_default.json)
  , gsCamDefApplied :: !(IORef (Float, Float))                  -- ^ Last (angle,distance) the render loop pushed to the live camera; lets a slider change apply live once without fighting mouselook/zoom
  , gsAvatarPrefs :: !(IORef AvatarPrefs)                        -- ^ Avatars panel prefs: name-tag size step / draw distance / occlusion (persisted to avatar_prefs.json)
    -- "Get up" (stuck-animation escape, 2026-11-09): the status bar shows it while either flag is set
  , gsSelfSeated :: !(IORef Bool)                               -- ^ Our avatar is on a seat or ground-sitting (OpenGirl's camera block writes it each frame)
  , gsAnimGranted :: !(IORef Bool)                              -- ^ This session we granted an object PERMISSION_TRIGGER_ANIMATION (set on Grant, never cleared)
  , gsGetUpRequested :: !(IORef Bool)                           -- ^ The Get up key was pressed (WndProc); the UI event dispatch runs it once
  }

maxConsoleLines :: Int
maxConsoleLines = 500

maxChatMessages :: Int
maxChatMessages = 200

newGUIState :: IO GUIState
newGUIState = do
  panelMap <- loadPanelState "gui_state.txt"
  -- [BARS-STAY] Nothing in the viewer switches the menu bar off on purpose: a file that says so is from before this rule.
  newGUIStateWith (Map.insert "MenuBar" True panelMap)

newGUIStateWith :: Map.Map Text Bool -> IO GUIState
newGUIStateWith panelMap = do
  con <- newIORef Seq.empty
  chat <- newIORef Seq.empty
  friends <- newIORef Map.empty
  nearby <- newIORef []
  youIdx <- newIORef (-1)
  nearbyRows <- newIORef []
  panels <- newIORef panelMap
  chatIn <- newIORef ""
  conScroll <- newIORef False
  -- True, not False: chat must OPEN at the bottom showing the newest lines.
  -- Starting False meant the panel came up scrolled to the top every launch and
  -- yeuph had to drag it down by hand once before live updates would follow
  -- (2026-08-02). Auto-follow already worked -- it just never got its first kick.
  chatScroll <- newIORef True
  derender <- newIORef Set.empty
  picked <- newIORef Nothing
  drawDist <- newIORef 128.0  -- 2026-09-13 owner: sessions start at 128 m, not 16 (DRAW_DIST env still overrides at init)
  camWallKnobs <- newIORef defaultCameraWallKnobs
  camWallStamp <- newIORef Nothing
  camWallDirty <- newIORef Nothing
  -- ADVANCED GRAPHICS (2026-09-14): shadow caster distances. Seeded to the shipped
  -- default here; ViewerStateInit overwrites it from viewer_config.json + env before
  -- the first frame, exactly like the collision-camera knobs above.
  gfxKnobs <- newIORef defaultGraphicsKnobs
  gfxStamp <- newIORef Nothing
  gfxDirty <- newIORef Nothing
  conFilter <- newIORef LogNormal
  imSessions <- newIORef Map.empty
  activeIM <- newIORef Nothing
  imTabForce <- newIORef False
  imSlots <- newIORef Map.empty
  imClearAsk <- newIORef Nothing
  nameCache <- newIORef Map.empty
  groupNameCache <- newIORef Map.empty
  nameLookupsSent <- newIORef Set.empty
  balance <- newIORef 0
  balanceKnown <- newIORef False
  scriptDlg <- newIORef Nothing
  loadUrlPrompt <- newIORef Nothing
  scriptTpPrompt <- newIORef Nothing
  scriptTpReplaceWin <- newIORef ScriptPrompts.replaceWindow0
  textBoxShownFor <- newIORef Nothing
  scriptBoxNew <- newIORef Map.empty
  simFps <- newIORef 0
  physFps <- newIORef 0
  tdil <- newIORef 1
  actScr <- newIORef 0
  actObj <- newIORef 0
  toasts <- newIORef []
  rlvStRef <- newIORef Nothing
  toastIdRef <- newIORef 11000
  notifyHistRef <- newIORef Seq.empty
  pendingNotifs <- newIORef []
  activeModal <- newIORef Nothing
  profileRef <- newIORef Nothing
  savedMutes <- loadMuteList
  mutedRef <- newIORef savedMutes
  mutedHereRef <- newIORef (savedMutes, Set.empty)
  blockedByAccountRef <- newIORef Set.empty
  muteToGridRef <- newIORef (\_ _ _ -> pure ())
  awayRef <- newIORef (0, 0)
  groupsRef <- newIORef []
  parcelRef <- newIORef T.empty
  musicURLRef <- newIORef T.empty
  parcelGeneral <- newIORef parcelGeneralUnknown
  objNames <- newIORef Map.empty
  ctxMenu <- newIORef Nothing
  invCtxMenu <- newIORef Nothing
  friendSearch <- newIORef T.empty
  friendsOnlineOnly <- newIORef False
  nearbySearch <- newIORef T.empty
  nearbySortRef <- newIORef 0
  chatFilt <- newIORef 0
  chatSearchRef <- newIORef T.empty
  derenderNames <- newIORef Map.empty
  groupSearch <- newIORef T.empty
  aboutOpen <- newIORef False
  consoleSearch <- newIORef T.empty
  commandsOpen <- newIORef False
  helpTabRequest <- newIORef Nothing
  cameraGuideOpen <- newIORef False
  cameraGuideShow <- newIORef True
  friendRemoveArm <- newIORef Nothing
  unmutedAt <- newIORef Nothing
  uploadPanel <- newUploadPanel
  -- SOUND DEFAULT BY FLAVOR (Yeuph 2026-11-13 06:27, via Envy): USER builds start with
  -- world sound and parcel music ON. DEV builds keep the 2026-08-16 muted default, which
  -- existed only so fleet test sessions around the clock stay quiet (see
  -- 'soundMutedByDefault'). Both toggles persist per-kit (WorldSoundMuted /
  -- ParcelMusicMuted in preferences.txt), so a choice made once in a kit sticks.
  -- Fleet legs are silent in either flavor: a replay boot spawns no audio worker
  -- (app/OpenGirl.hs "[REPLAY-EGRESS-BLOCK] site=audio.worker"); live legs set OPENGIRL_AUDIO=0.
  worldMuted <- newIORef soundMutedByDefault
  musicMuted <- newIORef soundMutedByDefault
  eventSearch <- newEventSearchState
  peopleSearch <- newPeopleSearchState
  placesSearch <- newPlacesSearchState
  groupSearchSt <- newGroupSearchState
  unifiedSearch <- newUnifiedSearchState
  oldBookmarks <- loadOldLocalBookmarks >>= newIORef
  oldBookmarksOpen <- newIORef False
  oldBookmarksDrawn <- newIORef []
  serverLandmarks <- newIORef emptyServerLandmarks
  serverLandmarksMemo <- newIORef Nothing
  landmarkRowsDrawn <- newIORef []
  landmarkPick <- newIORef Nothing
  tpHistPick <- newIORef Nothing
  invOfferLog <- newIORef []
  landmarkUndo <- newIORef Nothing
  landmarkHidden <- newIORef Map.empty
  landmarkCreateReq <- newIORef []
  landmarksWasOpen <- newIORef False
  camPosCache <- newIORef (0, 0, 0)
  regionCache <- newIORef T.empty
  tpHistory <- loadTeleportHistory "tp_history.txt"
  payDialog <- newIORef Nothing
  groupNotices <- newIORef Seq.empty
  noticeSubjectRef <- newIORef T.empty
  noticeBodyRef <- newIORef T.empty
  noticeSendingRef <- newIORef False
  minimapZoomRef <- newIORef 1.0
  minimapLabelsRef <- newIORef True
  groupMembers <- newIORef Map.empty
  groupMembersLoading <- newIORef Nothing
  groupProfile <- newIORef Nothing
  groupInfoView <- newIORef GroupInfoClosed
  groupMembersFlat <- newIORef []
  noticeBodies <- newIORef GNB.emptyNoticeBodies
  groupNoticeRowIds <- newIORef []
  worldMap <- newWorldMapState
  imSearchRef <- newIORef T.empty
  tpHistSearchRef <- newIORef T.empty
  busyModeRef <- newIORef False
  busyAnsweredRef <- newIORef Set.empty
  busyMsgRef <- newIORef "The Resident you messaged is in 'busy mode' and may not respond."
  showTimestampsRef <- newIORef True
  toastDurRef <- newIORef 8.0
  parcelDescRef <- newIORef T.empty
  ourAgentRef <- newIORef ""
  ourAppBytesRef <- newIORef Nothing
  profileEditRef <- newIORef False
  profileEditAboutRef <- newIORef T.empty
  groupRolesRef <- newIORef Map.empty
  groupTitlesRef <- newIORef Map.empty
  lastIMFromRef <- newIORef Nothing
  awayModeRef <- newIORef False
  chatLogRef <- newIORef True  -- Chat logging enabled by default
  regionRestartRef <- newIORef Nothing
  autoDeclineObjRef <- newIORef False
  autoDeclineGroupRef <- newIORef False
  chatFontScaleRef <- newIORef 1.0
  maxBandwidthRef <- newIORef 1500
  sessionStart <- getCurrentTime
  parcelTrafficRef <- newIORef 0
  quickPayRef <- newIORef [1, 10, 50, 100]
  friendNotesRef <- newIORef Map.empty
  -- Load friend notes from file
  savedNotes <- loadFriendNotes "friend_notes.txt"
  writeIORef friendNotesRef savedNotes
  universalSearchRef <- newIORef T.empty
  cameraPresetsRef <- newIORef []
  outfitsRef <- newIORef []
  savedOutfits <- loadOutfits "outfits.txt"
  writeIORef outfitsRef savedOutfits
  outfitRowIdsRef <- newIORef []
  outfitNameRef <- newIORef T.empty
  watchlistRef <- newIORef Set.empty
  savedWatchlist <- loadWatchlist "watchlist.txt"
  writeIORef watchlistRef savedWatchlist
  favoritesRef <- newIORef []
  savedFavs <- loadFavorites "favorites.txt"
  writeIORef favoritesRef savedFavs
  lastActivityRef <- newIORef sessionStart
  autoAfkRef <- newIORef 0
  dockLayoutRef <- newIORef emptyDockLayout
  panelPlacementRequestsRef <- newIORef []
  dockAppliedRef <- newIORef Map.empty
  floatSizeAppliedRef <- newIORef Map.empty
  advGfxPlaceDeferredRef <- newIORef 0
  elliePlaceDeferredRef <- newIORef 0
  panelsPlaceDeferredRef <- newIORef 0
  panelsRelaunchRef <- newIORef False
  profileSpawnAtRef <- newIORef Nothing
  savedDock <- loadDockLayout "dock_layout.txt"
  windowSizeRef <- newIORef (1920, 1080)
  writeIORef dockLayoutRef savedDock
  linkNumbersRef <- newIORef (LinkNumbers 0 Map.empty)
  renderedChatSendersRef <- newIORef []
  chatOverlayRef <- newIORef False
  chatOverlayLinesRef <- newIORef 8
  chatLastChannelRef <- newIORef Nothing
  chatLineRefusedRef <- newIORef False
  chatScrollLockRef <- newIORef False
  chatNewSinceLockRef <- newIORef 0
  chatUnreadRef <- newIORef 0
  gcSessionsRef <- newIORef Map.empty
  groupJoinsRef <- newIORef Map.empty
  gcActiveTabRef <- newIORef Nothing
  gcTabForceRef <- newIORef True
  groupPeopleShownRef <- newIORef False
  gcSearchRef <- newIORef T.empty
  profilePicksRef <- newIORef []
  pickExpandedRef <- newIORef ("", Set.empty)
  pickMoreRowIdsRef <- newIORef []
  nearbyFilterRef <- newIORef NearbyAll
  voiceUI <- newVoiceUIState
  babyGridStatsRef <- newIORef emptyBabyGridPanelStats
  prefsSearch <- newPrefsSearchState
  buildStateRef <- newBuildState
  invEnhanced <- newInvEnhancedState
  ellieState <- newEllieState
  ssaoEnabledRef <- newIORef True
  ssaoQualityRef <- newIORef 1
  sharpMapsRef <- newIORef 0          -- MAT S3: Auto (picked from the GPU heap)
  waterQualityRef <- newIORef 1
  shadowQualityRef <- newIORef (-1)   -- -1 = unresolved; startup reads the engine's real tier
  shadowsOffRef <- newIORef Nothing   -- [SHADOWS-OFF] absent = default (on); only an explicit choice is stored
  rtShadowsRef <- newIORef False
  rtReflRef <- newIORef False
  upscaleRef <- newIORef False
  upscaleSharpRef <- newIORef 0.5
  renderResolutionRef <- newIORef RenderNative
  windowedModeRef <- newIORef False
  lmSplitRef <- newIORef 80  -- Teleport-History reserve in PIXELS (static reveal: TP header+search). Saved table fills the window MINUS this, so the reveal stays constant at every window size
  skyPresetRef <- newIORef 0  -- 0=auto (server-driven)
  uiThemeRef <- newIORef =<< loadUiTheme  -- persisted UI theme (default 2=GothGirl)
  uiFrostRef <- newIORef =<< loadUiFrost
  uiScaleRef <- newIORef =<< loadUiScale  -- #10 persisted UI/text scale (4K default 1.5)
  camDefaultsRef <- newIORef =<< loadCameraDefaults  -- third-person camera-default framing prefs
  avatarPrefsRef <- newIORef =<< loadAvatarPrefs  -- Avatars panel: name-tag size / distance / occlusion
  camDef0 <- readIORef camDefaultsRef
  camDefAppliedRef <- newIORef (cdAngle camDef0, cdDistance camDef0)  -- seed = loaded default, so the render-loop applier is a no-op on frame 1
  showNameTagsRef <- newIORef True  -- #8 in-world avatar name tags: default ON
  faceCameraStandingRef <- newIORef False  -- face the camera while standing: default OFF (owner ruling 2026-09-24)
  musicVolumeRef <- newIORef 0.5
  masterVolumeRef <- newIORef 1.0
  sfxVolumeRef <- newIORef 0.8
  prefsForceAudioRef <- newIORef False
  uiViewportGeometryRef <- newIORef Map.empty
  prefsActiveTabRef <- newIORef 0
  perfActiveTabRef <- newIORef 0
  prefsCenteredOpenRef <- newIORef False
  profilePicsRef <- newIORef Map.empty
  profilePicFetchRef <- newIORef (\_ -> pure ())
  groupLeaveConfirmRef <- newIORef Nothing
  groupJoinAskRef <- newIORef Nothing
  debitAskRef <- newIORef Nothing
  payShownRef <- newIORef Map.empty
  friendSlotsRef <- newIORef Map.empty
  invTrashConfirmRef <- newIORef Nothing
  profileAboutHRef <- newIORef 260
  searchDetailWRef <- newIORef 320
  peopleDetailWRef <- newIORef 336
  toolbarCollapsedRef <- newIORef False
  logoutConfirmOpenRef <- newIORef False
  selfSeatedRef <- newIORef False
  animGrantedRef <- newIORef False
  getUpRequestedRef <- newIORef False
  musicPlayingRef <- newIORef False
  musicStoppedRef <- newIORef T.empty
  lmRenamingRef <- newIORef Nothing
  lmRenameTextRef <- newIORef T.empty
  lastFocusedRef <- newIORef Nothing
  annotState <- Annot.newAnnotationState
  djState <- newDJState
  broadcastState <- Broadcast.newBroadcastUI
  return GUIState
    { gsConsoleLog = con
    , gsChatMessages = chat
    , gsFriends = friends
    , gsNearby = nearby
    , gsNearbyYouIdx = youIdx
    , gsNearbyRows = nearbyRows
    , gsPanelOpen = panels
    , gsChatInput = chatIn
    , gsConsoleScrollBottom = conScroll
    , gsChatScrollBottom = chatScroll
    , gsDerendered = derender
    , gsPickedObject = picked
    , gsDrawDistance = drawDist
    , camWallKnobsRef = camWallKnobs
    , camWallConfigStampRef = camWallStamp
    , camWallConfigDirtyRef = camWallDirty
    , gfxKnobsRef = gfxKnobs
    , gfxConfigStampRef = gfxStamp
    , gfxConfigDirtyRef = gfxDirty
    , gsConsoleFilter = conFilter
    , gsIMSessions = imSessions
    , gsActiveIMTab = activeIM
    , gsIMTabForceSelect = imTabForce
    , gsIMSlots = imSlots
    , gsIMClearAsk = imClearAsk
    , gsNameCache = nameCache
    , gsGroupNameCache = groupNameCache
    , gsNameLookupsSent = nameLookupsSent
    , gsBalanceKnown = balanceKnown
    , gsBalance = balance
    , gsScriptDialog = scriptDlg
    , gsLoadURLPrompt = loadUrlPrompt
    , gsScriptTpPrompt = scriptTpPrompt
    , gsScriptTpReplaceWin = scriptTpReplaceWin
    , gsTextBoxShownFor = textBoxShownFor
    , gsScriptBoxNew = scriptBoxNew
    , gsSimFPS = simFps
    , gsPhysFPS = physFps
    , gsTimeDilation = tdil
    , gsActiveScripts = actScr
    , gsActiveObjects = actObj
    , gsToasts = toasts
    , gsRlvState = rlvStRef
    , gsNextToastId = toastIdRef
    , gsNotifyHistory = notifyHistRef
    , gsPendingNotifs = pendingNotifs
    , gsActiveModal = activeModal
    , gsProfile = profileRef
    , gsMuted = mutedRef
    , gsMutedHere = mutedHereRef
    , gsBlockedByAccount = blockedByAccountRef
    , gsMuteToGrid = muteToGridRef
    , gsAway = awayRef
    , gsGroups = groupsRef
    , gsParcelName = parcelRef
    , gsParcelDesc = parcelDescRef
    , gsParcelMusicURL = musicURLRef
    , gsParcelGeneral = parcelGeneral
    , gsObjectNames = objNames
    , gsContextMenu = ctxMenu
    , gsInvContextMenu = invCtxMenu
    , gsFriendsSearch = friendSearch
    , gsFriendsOnlineOnly = friendsOnlineOnly
    , gsNearbySearch = nearbySearch
    , gsNearbySortMode = nearbySortRef
    , gsChatFilter = chatFilt
    , gsChatSearch = chatSearchRef
    , gsDerenderedNames = derenderNames
    , gsGroupsSearch = groupSearch
    , gsAboutOpen = aboutOpen
    , gsConsoleSearch = consoleSearch
    , gsCommandsOpen = commandsOpen
    , gsHelpTabRequest = helpTabRequest
    , gsCameraGuideOpen = cameraGuideOpen
    , gsCameraGuideShow = cameraGuideShow
    , gsFriendRemoveArm = friendRemoveArm
    , gsUnmutedAt = unmutedAt
    , gsUploadPanel = uploadPanel
    , gsWorldSoundMuted = worldMuted
    , gsParcelMusicMuted = musicMuted
    , gsEventSearch = eventSearch
    , gsPeopleSearch = peopleSearch
    , gsPlacesSearch = placesSearch
    , gsGroupSearchSt = groupSearchSt
    , gsOldLocalBookmarks = oldBookmarks
    , gsOldBookmarksOpen = oldBookmarksOpen
    , gsOldBookmarksDrawn = oldBookmarksDrawn
    , gsServerLandmarks = serverLandmarks
    , gsServerLandmarksMemo = serverLandmarksMemo
    , gsLandmarkRowsDrawn = landmarkRowsDrawn
    , gsLandmarkPick = landmarkPick
    , gsTPHistPick = tpHistPick
    , gsInvOfferLog = invOfferLog
    , gsLandmarkUndo = landmarkUndo
    , gsLandmarkHidden = landmarkHidden
    , gsLandmarkCreateReq = landmarkCreateReq
    , gsLandmarksWasOpen = landmarksWasOpen
    , gsCamPosCache = camPosCache
    , gsRegionNameCache = regionCache
    , gsTeleportHistory = tpHistory
    , gsPayDialog = payDialog
    , gsGroupNotices = groupNotices
    , gsNoticeSubject = noticeSubjectRef
    , gsNoticeBody = noticeBodyRef
    , gsNoticeSending = noticeSendingRef
    , gsMinimapZoom = minimapZoomRef
    , gsMinimapLabels = minimapLabelsRef
    , gsGroupMembers = groupMembers
    , gsGroupMembersLoading = groupMembersLoading
    , gsGroupProfile = groupProfile
    , gsGroupInfo = groupInfoView
    , gsGroupMembersFlat = groupMembersFlat
    , gsNoticeBodies = noticeBodies
    , gsGroupNoticeRowIds = groupNoticeRowIds
    , gsWorldMap = worldMap
    , gsIMSearch = imSearchRef
    , gsTPHistSearch = tpHistSearchRef
    , gsBusyMode = busyModeRef
    , gsBusyMessage = busyMsgRef
    , gsBusyAnswered = busyAnsweredRef
    , gsShowTimestamps = showTimestampsRef
    , gsToastDuration = toastDurRef
    , gsOurAgentId = ourAgentRef
    , gsOurAppearanceBytes = ourAppBytesRef
    , gsProfileEditMode = profileEditRef
    , gsProfileEditAbout = profileEditAboutRef
    , gsGroupRoles = groupRolesRef
    , gsGroupTitles = groupTitlesRef
    , gsLastIMFrom = lastIMFromRef
    , gsAwayMode = awayModeRef
    , gsChatLogEnabled = chatLogRef
    , gsRegionRestart = regionRestartRef
    , gsAutoDeclineObjects = autoDeclineObjRef
    , gsAutoDeclineGroupInvites = autoDeclineGroupRef
    , gsChatFontScale = chatFontScaleRef
    , gsMaxBandwidth = maxBandwidthRef
    , gsSessionStart = sessionStart
    , gsParcelTraffic = parcelTrafficRef
    , gsQuickPayAmounts = quickPayRef
    , gsFriendNotes = friendNotesRef
    , gsUniversalSearch = universalSearchRef
    , gsCameraPresets = cameraPresetsRef
    , gsOutfits = outfitsRef
    , gsOutfitRowIds = outfitRowIdsRef
    , gsOutfitNameInput = outfitNameRef
    , gsWatchlist = watchlistRef
    , gsFavorites = favoritesRef
    , gsLastActivity = lastActivityRef
    , gsAutoAfkMinutes = autoAfkRef
    , gsDockLayout = dockLayoutRef
    , gsPanelPlacementRequests = panelPlacementRequestsRef
    , gsDockApplied = dockAppliedRef
  , gsFloatSizeApplied = floatSizeAppliedRef
  , gsAdvGfxPlaceDeferred = advGfxPlaceDeferredRef
  , gsElliePlaceDeferred = elliePlaceDeferredRef
  , gsPanelsPlaceDeferred = panelsPlaceDeferredRef
  , gsPanelsRelaunch = panelsRelaunchRef
    , gsLinkNumbers = linkNumbersRef
    , gsRenderedChatSenders = renderedChatSendersRef
    , gsProfileSpawnAt = profileSpawnAtRef
    , gsWindowSize = windowSizeRef
    , gsChatOverlay = chatOverlayRef
    , gsChatOverlayLines = chatOverlayLinesRef
    , gsChatLastChannel = chatLastChannelRef
    , gsChatLineRefused = chatLineRefusedRef
    , gsChatScrollLock = chatScrollLockRef
    , gsChatNewSinceLock = chatNewSinceLockRef
    , gsChatUnread = chatUnreadRef
    , gsGroupChatSessions = gcSessionsRef
    , gsGroupJoins = groupJoinsRef
    , gsGroupChatActiveTab = gcActiveTabRef
    , gsGroupChatTabForceSelect = gcTabForceRef
    , gsGroupChatSearch = gcSearchRef
    , gsGroupPeopleShown = groupPeopleShownRef
    , gsProfilePicks = profilePicksRef
    , gsPickExpanded = pickExpandedRef
    , gsPickMoreRowIds = pickMoreRowIdsRef
    , gsNearbyFilterMode = nearbyFilterRef
    , gsVoiceUI = voiceUI
    , gsBabyGridStats = babyGridStatsRef
    , gsPrefsSearch = prefsSearch
    , gsBuildState = buildStateRef
    , gsInvEnhanced = invEnhanced
    , gsEllie = ellieState
    , gsSSAOEnabled = ssaoEnabledRef
    , gsSSAOQuality = ssaoQualityRef
    , gsSharpMaps = sharpMapsRef
    , gsShadowQuality = shadowQualityRef
    , gsWaterQuality = waterQualityRef
    , gsShadowsOff = shadowsOffRef
    , gsRTShadowsEnabled = rtShadowsRef
    , gsRTReflectionsEnabled = rtReflRef
    , gsUpscaleEnabled = upscaleRef
    , gsUpscaleSharpness = upscaleSharpRef
    , gsRenderResolution = renderResolutionRef
    , gsWindowedMode = windowedModeRef
    , gsLandmarksSplit = lmSplitRef
    , gsUnifiedSearch = unifiedSearch
    , gsSkyPreset = skyPresetRef
    , gsUiTheme = uiThemeRef
    , gsUiScale = uiScaleRef
    , gsUiFrost = uiFrostRef
    , gsShowNameTags = showNameTagsRef
    , gsFaceCameraStanding = faceCameraStandingRef
    , gsMusicVolume = musicVolumeRef
    , gsMasterVolume = masterVolumeRef
    , gsSfxVolume = sfxVolumeRef
    , gsPrefsForceAudio = prefsForceAudioRef
    , gsUiViewportGeometry = uiViewportGeometryRef
    , gsPrefsActiveTab = prefsActiveTabRef
    , gsPerfActiveTab = perfActiveTabRef
    , gsPrefsCenteredOpen = prefsCenteredOpenRef
    , gsProfilePics = profilePicsRef
    , gsProfilePicFetch = profilePicFetchRef
    , gsGroupLeaveConfirm = groupLeaveConfirmRef
    , gsGroupJoinAsk = groupJoinAskRef
    , gsDebitAsk = debitAskRef
    , gsPayShown = payShownRef
    , gsFriendSlots = friendSlotsRef
    , gsInvTrashConfirm = invTrashConfirmRef
    , gsProfileAboutH = profileAboutHRef
    , gsSearchDetailW = searchDetailWRef
    , gsPeopleDetailW = peopleDetailWRef
    , gsToolbarCollapsed = toolbarCollapsedRef
    , gsLogoutConfirmOpen = logoutConfirmOpenRef
    , gsMusicPlaying = musicPlayingRef
    , gsMusicStopped = musicStoppedRef
    , gsLandmarkRenaming = lmRenamingRef
    , gsLandmarkRenameText = lmRenameTextRef
    , gsLastFocusedPanel = lastFocusedRef
    , gsAnnotation = annotState
    , gsDJ = djState
    , gsBroadcast = broadcastState
    , gsCamDefaults = camDefaultsRef
    , gsCamDefApplied = camDefAppliedRef
    , gsAvatarPrefs = avatarPrefsRef
    , gsSelfSeated = selfSeatedRef
    , gsAnimGranted = animGrantedRef
    , gsGetUpRequested = getUpRequestedRef
    }

appendLog :: IORef (Seq LogEntry) -> Int -> LogEntry -> IO ()
appendLog ref maxLen entry =
  -- W3: atomic, because worker threads log here too (an outfit Load's result
  -- line comes from its forked batch); a read-then-write raced the render
  -- thread's lines and could drop one.
  atomicModifyIORef' ref $ \s ->
    let s' = s |> entry
    in (if Seq.length s' > maxLen then Seq.drop 1 s' else s', ())

guiLog :: GUIState -> String -> IO ()
guiLog gs msg = do
  now <- getCurrentTime
  let ts = T.pack $ formatTime defaultTimeLocale "%H:%M:%S" now
  appendLog (gsConsoleLog gs) maxConsoleLines (LogEntry LogNormal (T.pack msg) ts)
  writeIORef (gsConsoleScrollBottom gs) True

guiLogInfo :: GUIState -> String -> IO ()
guiLogInfo gs msg = do
  now <- getCurrentTime
  let ts = T.pack $ formatTime defaultTimeLocale "%H:%M:%S" now
  appendLog (gsConsoleLog gs) maxConsoleLines (LogEntry LogInfo (T.pack msg) ts)
  writeIORef (gsConsoleScrollBottom gs) True

guiLogWarn :: GUIState -> String -> IO ()
guiLogWarn gs msg = do
  now <- getCurrentTime
  let ts = T.pack $ formatTime defaultTimeLocale "%H:%M:%S" now
  appendLog (gsConsoleLog gs) maxConsoleLines (LogEntry LogWarning (T.pack msg) ts)
  writeIORef (gsConsoleScrollBottom gs) True

guiLogError :: GUIState -> String -> IO ()
guiLogError gs msg = do
  now <- getCurrentTime
  let ts = T.pack $ formatTime defaultTimeLocale "%H:%M:%S" now
  appendLog (gsConsoleLog gs) maxConsoleLines (LogEntry LogError (T.pack msg) ts)
  writeIORef (gsConsoleScrollBottom gs) True

guiAddChat :: GUIState -> String -> String -> Int -> IO ()
guiAddChat gs from msg chatType = guiAddChatFrom gs from "" msg chatType

-- | [CHAT-NEWS] Somebody else's line went into Chat: counted on the Chat button until Chat or the chat bar shows it.
-- Called beside 'guiAddChat', not from it: that also carries our own lines and the viewer's own notes.
{-# INLINE guiChatNews #-}
guiChatNews :: GUIState -> IO ()
guiChatNews gs = do
  shown <- (||) <$> (Map.findWithDefault False "Chat" <$> readIORef (gsPanelOpen gs)) <*> readIORef (gsChatOverlay gs)
  unless shown $ atomicModifyIORef' (gsChatUnread gs) (\n -> (n + 1, ()))

-- | 'guiAddChat' for a line that has a known speaker: the agent UUID string goes
-- into 'cmSource' so the chat pane's name button can find that resident by key
-- rather than by matching the displayed name against the radar. Every other
-- caller keeps using 'guiAddChat' and records no source, which is correct --
-- "[System]", "[Friends]", object chat and relay chat have no single resident
-- behind them.
guiAddChatFrom :: GUIState -> String -> String -> String -> Int -> IO ()
guiAddChatFrom gs from srcUuid msg chatType = do
  now <- getCurrentTime
  let timeStr = liveTimeText now
      entry = ChatMessage (T.pack from) (T.pack msg) chatType timeStr (T.pack srcUuid)
  -- Atomic, like appendLog (W3): this runs on hs-render, on the UDP receive thread, and on worker
  -- threads (an outfit import's notice; a Library copy's outcome line). A read-then-write raced them
  -- and could drop a line. Every other writer of this ref is a plain clear (writeIORef).
  atomicModifyIORef' (gsChatMessages gs) $ \s ->
    let s' = s |> entry
    in (if Seq.length s' > maxChatMessages then Seq.drop 1 s' else s', ())
  -- Scroll-lock bookkeeping. 2026-09-13: arrival no longer sets
  -- gsChatScrollBottom. That one-shot FORCED the pane to the bottom on every
  -- message, which yanked a user who had scrolled up to read back (the LOCK
  -- button existed to work around exactly that). Following is now decided per
  -- frame, per child, by 'ScrollFollowBottom' against the live scroll position:
  -- pinned while you are at the bottom, silent once you scroll up, re-armed when
  -- you scroll back. The hard jump is kept for the paths that are unambiguous
  -- intent - sending a line, and releasing the lock.
  locked <- readIORef (gsChatScrollLock gs)
  when locked $ atomicModifyIORef' (gsChatNewSinceLock gs) (\n -> (n + 1, ()))
  -- Auto-log to file if enabled. [SMALLFILE-WRITER] 2026-11-05: ENQUEUED, never written here. This runs on the UDP
  -- receive thread for every arriving chat line (ucOnChat, CallbackWiring.hs) and on hs-render for the GUI's own
  -- lines; one held append on BoxName's D: froze the receive loop ~100 s and the circuit read it as silence. Same file
  -- name (UTC date, unchanged), same UTF-8 bytes; the writer counts any line it cannot write.
  logEnabled <- readIORef (gsChatLogEnabled gs)
  when logEnabled $ do
    let dateStr = formatTime defaultTimeLocale "%Y-%m-%d" now
        logFile = "chat_" ++ dateStr ++ ".log"
        logLine = "[" ++ formatTime defaultTimeLocale "%H:%M" now ++ "] " ++ from ++ ": " ++ msg   -- UTC, like the file name
    SFW.swAppend logFile SFW.EncUtf8 (T.pack (logLine ++ "\n"))

-- | [BARS-STAY] Close every window; the bars stay as they are.  No key and no button brings the menu bar back, and the
-- log-out saved it as closed: after "/closeall" or a ready-made layout it was gone for good.
{-# INLINE closeWindowsKeepBars #-}
closeWindowsKeepBars :: Map.Map Text Bool -> Map.Map Text Bool
closeWindowsKeepBars = Map.mapWithKey (\name open -> open && name `elem` ["MenuBar", "Toolbar", "StatsBar"])

guiTogglePanel :: GUIState -> Text -> IO ()
guiTogglePanel gs name = do
  before <- readIORef (gsPanelOpen gs)
  modifyIORef' (gsPanelOpen gs) $ \m ->
    Map.alter (\mv -> Just (maybe True not mv)) name m
  -- GUI-6 (2026-09-20, dC): the Panels chrome LAUNCHES as a full-height left column
  -- (Panels.panelsChromeDock).  Clearing its force-once memo on every toggle means it
  -- re-launches docked instead of reopening wherever it was last dragged, while staying
  -- freely movable for as long as it is open.
  -- Backlog (c) (2026-12-08): the memo alone no longer re-forces (an absent memo at SESSION START is
  -- a FirstUseEver launch, so a saved spot wins); the relaunch flag is what makes a toggle force the
  -- column again.
  when (name == "Panels") $ do
    modifyIORef' (gsDockApplied gs) (Map.delete "Panels")
    writeIORef (gsPanelsRelaunch gs) True
  -- MAP-5: any path that opens the World Map (panel checkbox, dock manager,
  -- generic toggle) must request region metadata, not just the menu-bar paths.
  -- G5 M5b: opening is the ONE time the map centres on our region ('worldMapShowAt' opens, then
  -- overrides it with its target).
  when (name == "WorldMap") $ do
    let wasOpen = Map.findWithDefault False "WorldMap" before
    when (not wasOpen) $ do
      writeIORef (wmsNeedsFetch (gsWorldMap gs)) True
      writeIORef (wmsCentreOnSelf (gsWorldMap gs)) True

-- | G5 M5b: centre the World Map on an explicit target (grid x, y). The view stays there: only opening
-- the map centres it on our region. The old per-frame fetch snapped every centre write (search hit,
-- "Show on map", pan) back to our region on the next frame, so a found region never stayed in view.
{-# INLINE worldMapCentreOn #-}
worldMapCentreOn :: WorldMapState -> Int -> Int -> IO ()
worldMapCentreOn wms gx gy = do
  writeIORef (wmsCentreOnSelf wms) False
  writeIORef (wmsCenterX wms) gx
  writeIORef (wmsCenterY wms) gy
  writeIORef (wmsNeedsFetch wms) True

-- | G5 M5b: open the World Map (if it is closed) centred on grid (gx, gy) with that region outlined in
-- gold and, given a region-local (x, y), a gold dot there. One call for every "Show on map" button
-- (search results; a script's teleport offer).
{-# INLINE worldMapShowAt #-}
worldMapShowAt :: GUIState -> Int -> Int -> Maybe (Float, Float) -> IO ()
worldMapShowAt gs gx gy mPos = do
  let wms = gsWorldMap gs
  isOpen <- Map.findWithDefault False "WorldMap" <$> readIORef (gsPanelOpen gs)
  when (not isOpen) $ guiTogglePanel gs "WorldMap"
  worldMapCentreOn wms gx gy
  writeIORef (wmsFoundRegion wms) (Just (gx, gy))
  writeIORef (wmsTargetPos wms) mPos

-- | Reverse lookup: toggle ID → panel name (for Ctrl+W close focused).
{-# INLINE panelNameFromToggleId #-}
panelNameFromToggleId :: Word32 -> Maybe Text
panelNameFromToggleId = PanelSpec.panelNameFromToggleId

-- | Shared Ctrl+W close body. WndProc and the in-process lifecycle gate use
-- the same manifest lookup, so focus-close cannot grow a second reverse map.
{-# INLINE closeFocusedPanelByToggleId #-}
closeFocusedPanelByToggleId :: GUIState -> Word32 -> IO Bool
closeFocusedPanelByToggleId gs focusId =
  case panelNameFromToggleId focusId of
    Just name -> do
      modifyIORef' (gsPanelOpen gs) (Map.insert name False)
      pure True
    Nothing -> pure False

guiSetFriendOnline :: GUIState -> String -> Bool -> IO ()
guiSetFriendOnline gs idStr online =
  modifyIORef' (gsFriends gs) $ Map.adjust (\fi -> fi { fiOnline = online }) idStr

guiSetFriendName :: GUIState -> String -> String -> IO ()
guiSetFriendName gs idStr name =
  modifyIORef' (gsFriends gs) $ Map.adjust (\fi -> fi { fiName = T.pack name }) idStr

guiSetFriendRightsGiven :: GUIState -> String -> Int -> IO ()
guiSetFriendRightsGiven gs idStr rights =
  modifyIORef' (gsFriends gs) $ Map.adjust (\fi -> fi { fiRightsGiven = rights }) idStr

guiAddFriend :: GUIState -> String -> String -> Bool -> Int -> Int -> IO ()
guiAddFriend gs idStr name online rightsGiven rightsHas =
  modifyIORef' (gsFriends gs) $ Map.insert idStr FriendInfo
    { fiName = T.pack name
    , fiOnline = online
    , fiRightsGiven = rightsGiven
    , fiRightsHas = rightsHas
    }

guiUpdateNearby :: GUIState -> [(Word8, Word8, Word8)] -> [String] -> Int -> IO ()
guiUpdateNearby gs positions uuidStrs youIdx = do
  -- Look up resolved names from name cache, then friends map as fallback
  nameCache <- readIORef (gsNameCache gs)
  friends <- readIORef (gsFriends gs)
  let avatars = zipWith (\(x,y,z) uid ->
        let name = case Map.lookup uid nameCache of
              Just n  -> T.pack n
              Nothing -> case Map.lookup uid friends of
                Just fi | not (T.null (fiName fi)) -> fiName fi
                _ -> T.pack uid
        -- ⚠ Z IS IN UNITS OF FOUR METRES. CoarseLocationUpdate packs Z into one
        -- byte by dividing by 4 (LLWorld::updateCoarseLocations does
        -- `pos.mV[VZ] = (F32)z_pos * 4.0f`). We were using the raw byte, so every
        -- consumer -- six vaFocusCamera sites and the distance sort -- placed the
        -- avatar at a QUARTER of its real altitude. That is literally why the
        -- camera ended up "underneath the world" when yeuph clicked a name
        -- (2026-08-02): someone standing at 60 m was being focused at 15 m.
        -- X and Y need no scaling; they are already metres across a 256 m region.
        in NearbyAvatar (T.pack uid) name
             (fromIntegral x) (fromIntegral y) (fromIntegral z * 4)) positions uuidStrs
  -- Detect arrivals/departures by comparing UUID sets
  oldAvatars <- readIORef (gsNearby gs)
  let oldUUIDs = Set.fromList [T.unpack (naUUID av) | av <- oldAvatars]
      newUUIDs = Set.fromList uuidStrs
      arrivals = Set.difference newUUIDs oldUUIDs
      departures = Set.difference oldUUIDs newUUIDs
      ourUUID = if youIdx >= 0 && youIdx < length uuidStrs then Just (uuidStrs !! youIdx) else Nothing
  -- Log arrivals (skip self and UUID-only names to avoid spam on first load)
  watchlist <- readIORef (gsWatchlist gs)
  mapM_ (\uid -> when (Just uid /= ourUUID && Map.member uid nameCache) $ do
    let name = case Map.lookup uid nameCache of { Just n -> n; Nothing -> uid }
        watched = Set.member uid watchlist
    if watched
      then do
        guiAddChat gs "[WATCH]" (name ++ " entered the area!") 0
        _ <- guiAddToast gs (T.pack "Watchlist Alert")
               (T.pack $ name ++ " entered the area") [] BS.empty 10
        pure ()
      -- yeuph 2026-08-02: generic arrival/departure spam is OUT of the chat panel
      -- ("we can't have the radar ... it just clogs everything up"). The Nearby
      -- panel already shows who is present, so this was duplicating it into the
      -- one surface where it drowned actual conversation. WATCHLIST entries above
      -- are deliberately kept -- an explicit per-person alert is the whole point of
      -- a watchlist, and it is rare rather than continuous.
      else pure ()
    ) (Set.toList arrivals)
  -- Log departures
  mapM_ (\uid -> when (Map.member uid nameCache) $ do
    let name = case Map.lookup uid nameCache of { Just n -> n; Nothing -> uid }
        watched = Set.member uid watchlist
    if watched
      then guiAddChat gs "[WATCH]" (name ++ " left the area") 0
      else pure ()   -- see the arrivals branch above (yeuph 2026-08-02)
    ) (Set.toList departures)
  writeIORef (gsNearby gs) avatars
  writeIORef (gsNearbyYouIdx gs) youIdx

guiDerender :: GUIState -> Word32 -> IO ()
guiDerender gs localId =
  modifyIORef' (gsDerendered gs) $ Set.insert localId

guiDerenderWithName :: GUIState -> Word32 -> Text -> IO ()
guiDerenderWithName gs localId name = do
  guiDerender gs localId
  modifyIORef' (gsDerenderedNames gs) $ Map.insert localId name

guiUnderender :: GUIState -> Word32 -> IO ()
guiUnderender gs localId = do
  modifyIORef' (gsDerendered gs) $ Set.delete localId
  modifyIORef' (gsDerenderedNames gs) $ Map.delete localId

guiClearDerender :: GUIState -> IO ()
guiClearDerender gs = do
  writeIORef (gsDerendered gs) Set.empty
  writeIORef (gsDerenderedNames gs) Map.empty

guiIsDerendered :: GUIState -> Word32 -> IO Bool
guiIsDerendered gs localId = do
  s <- readIORef (gsDerendered gs)
  return $ Set.member localId s

guiSetPick :: GUIState -> PickedObject -> IO ()
guiSetPick gs po = writeIORef (gsPickedObject gs) (Just po)

guiClearPick :: GUIState -> IO ()
guiClearPick gs = writeIORef (gsPickedObject gs) Nothing

-- | [OBJECT-NUMBER] We leave the region (a teleport or a border): the open object menu, the Inspector and Build's selection
-- (nothing fills that one yet) go. They name an object by the number this region gave it, and the next region gives the same
-- number to another object.
guiForgetObjects :: GUIState -> IO ()
guiForgetObjects gs = do
  writeIORef (gsContextMenu gs) Nothing
  guiClearPick gs
  modifyIORef' (gsBuildState gs) $ \bs -> bs { bsSelectedObjects = [] }

-- | Network rate tracker: snapshots stats every second to compute per-second rates.
data NetRateState = NetRateState
  { nrLastTime     :: !(IORef UTCTime)
  , nrLastStats    :: !(IORef (Int, Int, Int, Int))  -- ^ prev snapshot
  , nrPktsPerSec   :: !(IORef (Int, Int))  -- ^ (recv/s, sent/s)
  , nrBytesPerSec  :: !(IORef (Int, Int))  -- ^ (recv/s, sent/s)
  }

newNetRateState :: IO NetRateState
newNetRateState = do
  now <- getCurrentTime
  t <- newIORef now
  s <- newIORef (0, 0, 0, 0)
  p <- newIORef (0, 0)
  b <- newIORef (0, 0)
  return $ NetRateState t s p b

maxIMMessages :: Int
maxIMMessages = 500

-- | Add an IM message to a conversation. Creates the session if it doesn't exist.
-- partnerKey: raw 16-byte UUID of the conversation partner.
guiAddIMMessage :: GUIState -> BS.ByteString -> Text -> Text -> Bool -> IO ()
guiAddIMMessage gs key name text isMe = void (guiAddIMMessageAt gs Nothing key name text isMe)

-- | A live line's time as shown: Second Life time, the top bar's clock.
liveTimeText :: UTCTime -> Text
liveTimeText = T.pack . formatTime defaultTimeLocale "%H:%M" . sltLocalTime

-- | A stored message's time as shown: date and time, Second Life time.
storedTimeText :: UTCTime -> String
storedTimeText = formatTime defaultTimeLocale "%Y-%m-%d %H:%M" . sltLocalTime

-- | A shown time in the files that are read back (im_history.txt, tp_history.txt; chat_history.txt is written the same
-- way) names its clock: "14:05 SLT". Builds before 2026-12-22 wrote a bare "14:05", in UTC and without a day, so it
-- can't be converted: it is shown as "14:05 UTC", and stays so in every later save.
timeToFile, timeFromFile :: Text -> Text
timeToFile t
  | T.null t || T.pack " UTC" `T.isSuffixOf` t = t
  | otherwise = t <> T.pack " SLT"
timeFromFile t
  | T.null t || T.pack " UTC" `T.isSuffixOf` t = t
  | otherwise = maybe (t <> T.pack " UTC") id (T.stripSuffix (T.pack " SLT") t)

-- | One more message from while we were away is on show; 'guiAwayTick' announces them together.
guiNoteAway :: GUIState -> IO ()
guiNoteAway gs = do
  now <- getMonotonicTime
  atomicModifyIORef' (gsAway gs) (\(n, _) -> ((n + 1, now), ()))

-- | Render thread: ONE toast for all of them, once none has come for 3 s.
guiAwayTick :: GUIState -> IO ()
guiAwayTick gs = do
  now <- getMonotonicTime
  n <- atomicModifyIORef' (gsAway gs) (\s@(k, lastT) -> if k > 0 && now - lastT >= 3 then ((0, 0), k) else (s, 0))
  when (n > 0) $ do
    dur <- readIORef (gsToastDuration gs)
    void $ guiAddToast gs (T.pack "While you were away")
      (T.pack (if n == 1 then "1 message" else show n ++ " messages")) [] BS.empty dur

-- | 'guiAddIMMessage' with the time it was written (Nothing = now). Returns how the write of its log line ends
-- (Nothing = the log is off).
guiAddIMMessageAt :: GUIState -> Maybe UTCTime -> BS.ByteString -> Text -> Text -> Bool -> IO (Maybe (IO SFW.Saved))
guiAddIMMessageAt gs mWritten partnerKey partnerName msgText isMe = do
  now <- getCurrentTime
  active <- readIORef (gsActiveIMTab gs)
  -- [IM-CLOSED] The tab looked at last is read only while the Messages window is open: a line from that person, or in
  -- that group, got no number anywhere once the window was closed.
  imOpen <- Map.findWithDefault False "IM" <$> readIORef (gsPanelOpen gs)
  let timeStr = maybe (liveTimeText now) (T.pack . storedTimeText) mWritten
      -- The log file keeps its UTC clock, in the file name and on every line.
      (dateStr, logTime) = case mWritten of
        Nothing -> (formatTime defaultTimeLocale "%Y-%m-%d" now, formatTime defaultTimeLocale "%H:%M" now)
        Just t  -> (formatTime defaultTimeLocale "%Y-%m-%d" t, formatTime defaultTimeLocale "%Y-%m-%d %H:%M" t)
      msg = IMMessage
        { imFrom = if isMe then "You" else partnerName
        , imText = msgText
        , imTime = timeStr
        , imIsMe = isMe
        }
      isActive = imOpen && active == Just partnerKey
      addUnread = if isMe || isActive then 0 else 1
  modifyIORef' (gsIMSessions gs) $ \sessions ->
    let sess = case Map.lookup partnerKey sessions of
          Just s  -> s { isMessages = trimSeq (isMessages s |> msg)
                       -- 2026-09-13: arrival no longer FORCES the pane to the
                       -- bottom. Forcing defeats a deliberate scroll-up (the user
                       -- reading back gets yanked the moment anyone speaks), and
                       -- it is now redundant: 'ScrollFollowBottom' pins the pane
                       -- every frame while the view is already at the bottom. Keep
                       -- the hard kick only where the user cannot have a scroll
                       -- position worth preserving: their OWN send, and a
                       -- conversation that is not the one on screen (which gets
                       -- pinned again on the switch anyway).
                       , isScrollBottom = isMe || isScrollBottom s
                                          || not (isActive || isWindowOpen s)
                       , isUnread = isUnread s + (if isWindowOpen s then 0 else addUnread)   -- [POPOUT-STAYS] in view
                       , isTyping = False }
          Nothing -> IMSession
            { isPartnerName = partnerName
            , isMessages = Seq.singleton msg
            , isScrollBottom = True
            , isUnread = addUnread
            , isGroup = False
            , isWindowOpen = False
            , isTyping = False
            , isOurTyping = False
            , isMuted = False
            }
    in Map.insert partnerKey sess sessions
  -- bug-im-tabs-v2 (2026-05-16): message-arrival NEVER overwrites
  -- gsActiveIMTab. The read-then-conditional-write pattern raced with the
  -- TabChanged click handler (TOCTOU on gsActiveIMTab between UDP thread
  -- reading Nothing and click thread writing Just B), producing the
  -- frame-rate-tied tab oscillation yeuph reported. Removed entirely:
  -- if activeTab=Nothing on first ever message, renderIM falls back to
  -- `fst (head sessionList)` for currentTab, and ImGui's default first-
  -- tab-visible behavior shows it. Only user-click paths (guiSetActiveIM,
  -- guiOpenIMSession, guiOpenGroupIMSession) write gsActiveIMTab now.
  -- IM arrival does NOT auto-open the Messages window (yeuph 2026-06-20: no window
  -- should pop up unintentionally). The unread count still increments, so the
  -- status-bar IM badge + toast still notify; only user-click paths
  -- (guiOpenIMSession / guiOpenIMWindow) actually open the window.
  -- Auto-log IM to file. [SMALLFILE-WRITER]: enqueued, never written here (the UDP thread's ucOnIM reaches this
  -- for every arriving IM; the chat-log note above has the why).
  logEnabled <- readIORef (gsChatLogEnabled gs)
  if not logEnabled then pure Nothing else do
    let safeName = map (\c -> if c `elem` ("/\\:*?\"<>|" :: String) then '_' else c) (T.unpack partnerName)
        logFile = "im_" ++ safeName ++ "_" ++ dateStr ++ ".log"
        sender = if isMe then "You" else T.unpack partnerName
        logLine = "[" ++ logTime ++ "] " ++ sender ++ ": " ++ T.unpack msgText
    Just <$> SFW.swAppendTold logFile SFW.EncUtf8 (T.pack (logLine ++ "\n"))
  where
    trimSeq s = if Seq.length s > maxIMMessages then Seq.drop 1 s else s

{-# INLINE groupSessionTitle #-}
-- | A group IM session's title from the member's groups list, if that list has the group yet
-- ('GroupTitle.knownGroupTitle': raw 16-byte key, case-folded id match).
groupSessionTitle :: [GroupInfo] -> BS.ByteString -> Maybe Text
groupSessionTitle groups = GroupTitle.knownGroupTitle (groupTitlePairs groups)

groupTitlePairs :: [GroupInfo] -> [(String, String)]
groupTitlePairs groups = [ (giGroupId g, giName g) | g <- groups ]

{-# INLINE guiRetitleGroupSessions #-}
-- | Re-title open group sessions from @gsGroups@. Call after @gsGroups@ is written: a message
-- can open a session before the groups list has arrived, and that session is titled with the
-- group id until then.
guiRetitleGroupSessions :: GUIState -> IO ()
guiRetitleGroupSessions gs = do
  groups <- readIORef (gsGroups gs)
  let pairs = groupTitlePairs groups
      retitle k s =
        if isGroup s then s { isPartnerName = GroupTitle.groupSessionTitleAfter pairs k (Just (isPartnerName s)) }
                     else s
  sessions <- readIORef (gsIMSessions gs)
  -- Also called from the panel renderers (a session restored from disk with an id title is upgraded
  -- once the groups list is there): write only when a title actually changes.
  when (or [ isPartnerName (retitle k s) /= isPartnerName s | (k, s) <- Map.toList sessions, isGroup s ]) $
    modifyIORef' (gsIMSessions gs) (Map.mapWithKey retitle)

-- | Add a group IM message. Like guiAddIMMessage but creates group sessions.
guiAddGroupIMMessage :: GUIState -> BS.ByteString -> Text -> Text -> Bool -> IO ()
guiAddGroupIMMessage gs groupKey groupName msgText isMe = do
  timeStr <- liveTimeText <$> getCurrentTime
  active <- readIORef (gsActiveIMTab gs)
  imOpen <- Map.findWithDefault False "IM" <$> readIORef (gsPanelOpen gs)   -- [IM-CLOSED]
  gcActive <- readIORef (gsGroupChatActiveTab gs)
  groups <- readIORef (gsGroups gs)
  -- Owner 09-28 (lane A's note): the third argument is the LINE's sender label, and a new session
  -- used to take it as its TITLE, so group tabs read like the first speaker. Title a group session
  -- from the member's own groups list; the group id until that name is known (upgraded then).
  let pairs = groupTitlePairs groups
  let msg = IMMessage
        -- Own lines: the same self label as 1:1 IM. Both send paths (IM window and Group Chat
        -- panel) pass the SESSION's name here, and a session is named after whoever spoke first,
        -- so the owner's own lines read "<first speaker>: ..." (owner 27b, "Khaos Republic").
        -- Incoming lines: callers pass the real sender.
        { imFrom = if isMe then "You" else groupName
        , imText = msgText
        , imTime = timeStr
        , imIsMe = isMe
        }
      isActive = imOpen && active == Just groupKey
      addUnread = if isMe || isActive then 0 else 1
  modifyIORef' (gsIMSessions gs) $ \sessions ->
    let sess = case Map.lookup groupKey sessions of
          Just s  -> s { isMessages = trimSeq (isMessages s |> msg)
                       -- See guiAddIMMessage: same arrival-vs-scroll-up rule.
                       -- 'isShowing', not 'isActive': the Group Chat panel tracks
                       -- its own active tab, so a group can be on screen while
                       -- gsActiveIMTab names something else.
                       , isScrollBottom = isMe || isScrollBottom s
                                          || not (isActive || gcActive == Just groupKey || isWindowOpen s)
                       , isUnread = isUnread s + (if isWindowOpen s then 0 else addUnread)
                       , isGroup = True
                       , isPartnerName = GroupTitle.groupSessionTitleAfter pairs groupKey
                                           (Just (isPartnerName s)) }
          Nothing -> IMSession
            { isPartnerName = GroupTitle.groupSessionTitleAfter pairs groupKey Nothing
            , isMessages = Seq.singleton msg
            , isScrollBottom = True
            , isUnread = addUnread
            , isGroup = True
            , isWindowOpen = False
            , isTyping = False
            , isOurTyping = False
            , isMuted = False
            }
    in Map.insert groupKey sess sessions
  -- bug-im-tabs-v2 (2026-05-16): see guiAddIMMessage above; same removal for
  -- group-IM arrivals. Race-free now — only user-click paths write the
  -- active tab.
  -- No auto-open of the Messages window on group-IM arrival either (yeuph
  -- 2026-06-20) — see guiAddIMMessage. Unread badge still notifies.
  where
    trimSeq s = if Seq.length s > maxIMMessages then Seq.drop 1 s else s

-- | Set the active IM tab and clear its unread count.
guiSetActiveIM :: GUIState -> BS.ByteString -> IO ()
guiSetActiveIM gs partnerKey = do
  writeIORef (gsActiveIMTab gs) (Just partnerKey)
  writeIORef (gsIMTabForceSelect gs) True
  guiClearIMUnread gs partnerKey
  guiPinIMScrollBottom gs partnerKey

-- | Record the active IM tab WITHOUT arming the one-shot SetSelected.
--
-- For use when ImGui ALREADY moved the selection — i.e. echoing a user click
-- arriving as EVT_TAB_CHANGED. Re-asserting SetSelected on the tab ImGui just
-- selected is redundant, and it is actively harmful:
--
-- 'gsIMTabForceSelect' is a one-shot in Haskell state, but it gets BAKED INTO the
-- submitted UICmd list, and 'PanelSubmit' pokes that list into a persistent buffer
-- and RESUBMITS IT for 4 more frames. So the flag is spent on the rebuild frame
-- while the engine keeps receiving ImGuiTabItemFlags_SetSelected for the OLD tab.
-- A REPLAYED ONE-SHOT IS NOT A ONE-SHOT. Click another tab inside that ~420 ms
-- window (11-12 fps) and the resubmit yanks the selection back, which fires another
-- TabChanged, which re-arms the flag — the fast-double-click oscillation yeuph
-- reproduced on 2026-08-02 ("as soon as I do a double click in under a second, they
-- rapidly oscillate", and it stops when he clicks elsewhere).
--
-- Distinct from the badge-in-the-ImGui-ID loop fixed by '###' in Panels.hs: that one
-- was SELF-SUSTAINING with no input. This one needs continued fast input. Both are
-- real; fixing either alone leaves the other.
guiSetActiveIMFromClick :: GUIState -> BS.ByteString -> IO ()
guiSetActiveIMFromClick gs partnerKey = do
  writeIORef (gsActiveIMTab gs) (Just partnerKey)
  guiClearIMUnread gs partnerKey
  guiPinIMScrollBottom gs partnerKey

-- | Re-arm the one-shot "scroll this conversation to the bottom" flag.
--
-- Needed because the IM/group message pane is ONE ImGui child reused by every
-- tab: ImGui keeps scroll per child window, so switching conversations carries
-- the previous one's offset into the new one and the newest line is off-screen
-- (yeuph 2026-09-13: "especially when moving between tabs"). Every path that
-- changes which conversation is showing calls this; the per-frame
-- 'ScrollFollowBottom' then keeps it pinned until the user scrolls up.
guiPinIMScrollBottom :: GUIState -> BS.ByteString -> IO ()
{-# INLINE guiPinIMScrollBottom #-}
guiPinIMScrollBottom gs partnerKey =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isScrollBottom = True }) partnerKey

-- | Stable per-conversation message-pane child label: prefix + hex of the session
-- key. ImGui keys scroll offset by child id, so each conversation keeps its own.
guiConvChildLabel :: Text -> BS.ByteString -> Text
guiConvChildLabel prefix key = prefix <> T.pack (concatMap hex2 (BS.unpack key))
  where hex2 b = [digit (b `div` 16), digit (b `mod` 16)]
        digit n = "0123456789abcdef" !! fromIntegral n
{-# INLINE guiConvChildLabel #-}

-- | Clear unread count for a conversation.
guiClearIMUnread :: GUIState -> BS.ByteString -> IO ()
guiClearIMUnread gs partnerKey =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isUnread = 0 }) partnerKey

-- | Open or focus an IM session (e.g. from Friends panel).
-- Creates an empty session if none exists.
guiOpenIMSession :: GUIState -> BS.ByteString -> Text -> IO ()
--
-- ⛔ 2026-09-13: this used to create the session with @isWindowOpen = True@, and
-- every caller (right-click IM, Friends, Nearby, Profile, group member, People
-- Search) then ALSO called 'guiOpenIMWindow'. So "IM this person" opened a
-- FLOATING pop-out and the docked Messages panel at the same time - yeuph: "it
-- doesn't really open a proper messages panel to them ... it seems like it
-- duplicates panels with the messages panel". Opening a conversation now means
-- the DOCKED panel with that tab active, and nothing else; a pop-out happens
-- only when the user presses Pop Out. An already-popped-out conversation is
-- pulled back into the panel, because that is what the user just asked to see.
guiOpenIMSession gs partnerKey partnerName = do
  modifyIORef' (gsIMSessions gs) $ \sessions ->
    case Map.lookup partnerKey sessions of
      Just s  -> Map.insert partnerKey
                   (s { isWindowOpen = False, isScrollBottom = True
                      -- 2026-09-13: a session first opened before the name
                      -- reply landed carries "(unknown)" or a bare UUID; a
                      -- later opener that knows the real name renames it.
                      , isPartnerName = if betterName (isPartnerName s) partnerName
                                          then partnerName else isPartnerName s })
                   sessions
      Nothing -> Map.insert partnerKey IMSession
        { isPartnerName = partnerName
        , isMessages = Seq.empty
        , isScrollBottom = True
        , isUnread = 0
        , isGroup = False
        , isWindowOpen = False
        , isTyping = False
        , isOurTyping = False
        , isMuted = False
        } sessions
  writeIORef (gsActiveIMTab gs) (Just partnerKey)
  writeIORef (gsIMTabForceSelect gs) True
  modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True

-- | Is @new@ a real name where @old@ is only a placeholder ("(unknown)", empty,
-- or a bare UUID string)? Used to upgrade a session title, never to downgrade one.
betterName :: Text -> Text -> Bool
betterName old new =
  placeholder old && not (placeholder new)
  where
    placeholder t = T.null t || t == "(unknown)" || looksLikeUuid t
    looksLikeUuid t = T.length t == 36 && T.count "-" t == 4

-- | Open or focus a GROUP IM session (e.g. from Groups panel).
-- Like guiOpenIMSession but marks the session as isGroup = True.
guiOpenGroupIMSession :: GUIState -> BS.ByteString -> Text -> IO ()
guiOpenGroupIMSession gs groupKey groupName = do
  modifyIORef' (gsIMSessions gs) $ \sessions ->
    case Map.lookup groupKey sessions of
      Just s  -> Map.insert groupKey
                   (s { isGroup = True, isWindowOpen = False
                      , isScrollBottom = True
                      -- Callers pass the group's name: it replaces an id-titled session.
                      , isPartnerName = if T.null groupName then isPartnerName s else groupName
                      }) sessions
      Nothing -> Map.insert groupKey IMSession
        { isPartnerName = groupName
        , isMessages = Seq.empty
        , isScrollBottom = True
        , isUnread = 0
        , isGroup = True
        -- Docked, like guiOpenIMSession: see the note there.
        , isWindowOpen = False
        , isTyping = False
        , isOurTyping = False
        , isMuted = False
        } sessions
  writeIORef (gsActiveIMTab gs) (Just groupKey)
  writeIORef (gsIMTabForceSelect gs) True
  modifyIORef' (gsPanelOpen gs) $ Map.insert "IM" True

-- | Close an IM window (hide it, keep the session and history).
-- | UN-POP a conversation: close its floating window, KEEP the conversation.
--
-- ⚠ Despite the name this has never removed anything, and that is correct for its
-- callers (the popped-out window's own X returns the conversation to the docked
-- panel). It is NOT what "close this conversation" means -- see
-- 'guiRemoveIMSession'.
guiCloseIMSession :: GUIState -> BS.ByteString -> IO ()
guiCloseIMSession gs partnerKey =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isWindowOpen = False }) partnerKey

-- | REMOVE a conversation entirely -- what the tab's X means.
--
-- The tab strip is built from every entry in gsIMSessions, so merely clearing
-- isWindowOpen left the session in the map and the tab came straight back. What
-- yeuph saw was ImGui's own p_open behaviour: it stops drawing the tab on the
-- frame the X is clicked, then we resubmit the same tab because the session still
-- exists -- "it closes for a frame or two and then pops back up and pushes the
-- tabs over again" (2026-08-02). The flicker was the whole fix working except for
-- the part that actually deletes.
--
-- Also clears the active tab if it was this one -- otherwise gsActiveIMTab points
-- at a session that no longer exists. Its slot stays its own: a late click on it
-- finds no conversation and does nothing.
guiRemoveIMSession :: GUIState -> BS.ByteString -> IO ()
guiRemoveIMSession gs partnerKey = do
  modifyIORef' (gsIMSessions gs) (Map.delete partnerKey)
  active <- readIORef (gsActiveIMTab gs)
  when (active == Just partnerKey) $ writeIORef (gsActiveIMTab gs) Nothing
  -- The question that its "Clear" asked goes with it, or it stands there again when that person writes.
  modifyIORef' (gsIMClearAsk gs) (\asked -> if asked == Just partnerKey then Nothing else asked)

-- | Open (pop out) an IM session as a floating window.
guiOpenIMWindow :: GUIState -> BS.ByteString -> IO ()
guiOpenIMWindow gs partnerKey =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isWindowOpen = True, isUnread = 0 }) partnerKey

-- | Toggle mute on an IM conversation (suppress toast notifications).
guiToggleIMMute :: GUIState -> BS.ByteString -> IO Bool
guiToggleIMMute gs partnerKey = do
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isMuted = not (isMuted s) }) partnerKey
  sessions <- readIORef (gsIMSessions gs)
  case Map.lookup partnerKey sessions of
    Just s  -> return (isMuted s)
    Nothing -> return False

-- | Set typing indicator for an IM session (partner is typing).
guiSetIMTyping :: GUIState -> BS.ByteString -> Bool -> IO ()
guiSetIMTyping gs partnerKey typing =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isTyping = typing }) partnerKey

-- | Switch busy mode.  Everybody may get its answer again ([BUSY-ONCE]; Linden's viewer: llagent.cpp:1627).
-- The list is emptied while busy mode is off: a message that comes in between is not answered twice.
guiSetBusyMode :: GUIState -> Bool -> IO ()
guiSetBusyMode gs on = do
  atomicWriteIORef (gsBusyMode gs) False
  atomicWriteIORef (gsBusyAnswered gs) Set.empty
  when on $ atomicWriteIORef (gsBusyMode gs) True

-- | Set our typing state for an IM session (we are typing).
guiSetOurTyping :: GUIState -> BS.ByteString -> Bool -> IO ()
guiSetOurTyping gs partnerKey typing =
  modifyIORef' (gsIMSessions gs) $
    Map.adjust (\s -> s { isOurTyping = typing }) partnerKey

-- | Cache a resolved display name.
-- | Drop the legacy @" Resident"@ surname.
--
-- ⚠ LOAD-BEARING, not cosmetic. 'wireNameReply' already stores names this way in
-- gsNameCache (@if lastName == "Resident" then firstName@), and gsNearby is built
-- from that cache -- but ChatFromSimulator's FromName carries the FULL legacy name.
-- So a chat row said "someuser Resident" while the nearby entry said
-- "someuser", and the name-click lookup compared the two and missed. Clicking
-- did nothing, silently, for exactly those avatars and no others -- which is the
-- pattern yeuph spotted unaided ("the one person it's not working for has Resident
-- in their name"). Normalising at the chat boundary makes both sides agree AND
-- gives the display he wanted: nobody's surname should read "Resident".
normalizeAvatarName :: String -> String
normalizeAvatarName n
  | suffix `isSuffixOf` n && length n > length suffix = take (length n - length suffix) n
  | otherwise = n
  where suffix = " Resident"

guiCacheName :: GUIState -> String -> String -> IO ()
guiCacheName gs uuidStr name =
  modifyIORef' (gsNameCache gs) $ Map.insert uuidStr name

-- | Look up a cached display name.
guiLookupName :: GUIState -> String -> IO (Maybe String)
guiLookupName gs uuidStr = do
  cache <- readIORef (gsNameCache gs)
  return $ Map.lookup uuidStr cache

-- | Cache a group's name (UUIDGroupNameReply).
guiCacheGroupName :: GUIState -> String -> String -> IO ()
guiCacheGroupName gs uuidStr name =
  modifyIORef' (gsGroupNameCache gs) $ Map.insert uuidStr name

-- | The names known right now, for About Land's Owner/Group rows: a person from the
-- name cache; a group from our own groups, then the group-name cache. Reads only.
guiPartyResolver :: GUIState -> IO (LookupKind -> LLUUID -> Maybe String)
guiPartyResolver gs = do
  names <- readIORef (gsNameCache gs)
  groupNames <- readIORef (gsGroupNameCache gs)
  groups <- readIORef (gsGroups gs)
  let ours = Map.fromList [(giGroupId gi, giName gi) | gi <- groups]
  return $ \k u -> let s = uuidToString u in case k of
    AgentName -> Map.lookup s names
    GroupName -> case Map.lookup s ours of
      Just n  -> Just n
      Nothing -> Map.lookup s groupNames

-- | Set L$ balance.
guiSetBalance :: GUIState -> Int -> IO ()
guiSetBalance gs bal = do
  writeIORef (gsBalance gs) bal
  writeIORef (gsBalanceKnown gs) True

-- | Show a script dialog popup.
guiSetScriptDialog :: GUIState -> ScriptDialogData -> IO ()
guiSetScriptDialog gs sd = writeIORef (gsScriptDialog gs) (Just sd)

-- | Dismiss the script dialog.
guiClearScriptDialog :: GUIState -> IO ()
guiClearScriptDialog gs = writeIORef (gsScriptDialog gs) Nothing

-- | Show a script's llLoadURL offer (replaces an earlier one). The message is forced before it is published:
-- the UDP thread writes, hs-render reads, and only one thread ever evaluates it.
guiSetLoadURL :: GUIState -> ScriptPrompts.LoadURLMsg -> IO ()
guiSetLoadURL gs m = m `seq` writeIORef (gsLoadURLPrompt gs) (Just m)

-- | Dismiss the llLoadURL offer (Open or Ignore).
guiClearLoadURL :: GUIState -> IO ()
guiClearLoadURL gs = writeIORef (gsLoadURLPrompt gs) Nothing

-- | Show a script's llMapDestination offer; True when it replaced an unanswered one. The message is forced before
-- it is published: the UDP thread is its sole forcer (domain gsScriptTpPrompt), hs-render only reads it.
guiSetScriptTp :: GUIState -> ScriptPrompts.ScriptTeleportMsg -> IO Bool
guiSetScriptTp gs m = m `seq` atomicModifyIORef' (gsScriptTpPrompt gs) (\old -> (Just m, maybe False (const True) old))

-- | Dismiss the llMapDestination offer (Teleport, Ignore or the window X).
guiClearScriptTp :: GUIState -> IO ()
guiClearScriptTp gs = writeIORef (gsScriptTpPrompt gs) Nothing

-- | Count one llMapDestination offer at 'now' (seconds) in the replaced-offer window; Just n when that closes a
-- window in which n unanswered offers were replaced (the caller logs it: at most one line per minute).
guiStepScriptTpWindow :: GUIState -> Double -> Bool -> IO (Maybe Int)
guiStepScriptTpWindow gs now replaced =
  atomicModifyIORef' (gsScriptTpReplaceWin gs) (ScriptPrompts.stepReplaceWindow now replaced)

-- | Add a toast notification. Auto-expires after given seconds. Logged to the notification history.
guiAddToast :: GUIState -> Text -> Text -> [ToastAction] -> BS.ByteString -> Float -> IO Word32
guiAddToast gs title msg actions = addToast True gs title msg (const actions)

-- | A toast whose event its pending notification already logs with the sender's own message
-- (a teleport or friendship request): the history keeps ONE entry per event (Envy 11-03).
guiAddToastUnlogged :: GUIState -> Text -> Text -> [ToastAction] -> BS.ByteString -> Float -> IO Word32
guiAddToastUnlogged gs title msg actions = addToast False gs title msg (const actions)

-- | A toast that asks: the labels of its yes and its no. The two buttons carry the toast's own number.
guiAddQuestionToast :: GUIState -> Text -> Text -> (Text, Text) -> BS.ByteString -> Float -> IO Word32
guiAddQuestionToast gs title msg (yes, no) = addToast True gs title msg $ \n ->
  [ ToastAction yes (fromIntegral (W.toastButton (fromIntegral n) W.ToastYes))
  , ToastAction no  (fromIntegral (W.toastButton (fromIntegral n) W.ToastNo)) ]

addToast :: Bool -> GUIState -> Text -> Text -> (Word32 -> [ToastAction]) -> BS.ByteString -> Float -> IO Word32
addToast logged gs title msg actions payload ttlSeconds = do
  now <- getCurrentTime
  -- B2 M1: atomic ID allocation. guiAddToast is called from UDP/EQG callback
  -- threads (incoming IMs, friend/group events) as well as the main thread, so
  -- a racy read-then-bump produced duplicate toast IDs (widget-ID collisions).
  tid <- atomicModifyIORef' (gsNextToastId gs) (\n -> (n + 1, n))
  let expiry = addUTCTime (realToFrac ttlSeconds) now
      toast = ToastNotification
        { tnId = tid
        , tnTitle = title
        , tnMessage = msg
        , tnActions = actions tid
        , tnExpiry = expiry
        , tnData = payload
        }
  atomicModifyIORef' (gsToasts gs) (\ts -> (toast : ts, ()))  -- B2 M1: atomic append (cross-thread)
  when logged $ logNotifyHistory gs now title msg
  return tid

-- | Append one line to the notification history (the newest 100 stay). Atomic: toasts and
-- pending notifications arrive on the UDP/EQG callback threads as well as the main thread, so
-- a plain read-modify-write could drop a line.
logNotifyHistory :: GUIState -> UTCTime -> Text -> Text -> IO ()
logNotifyHistory gs now title msg =
  atomicModifyIORef' (gsNotifyHistory gs) $ \h ->
    let h' = h |> (liveTimeText now, title, msg)
    in (if Seq.length h' > 100 then Seq.drop 1 h' else h', ())

-- | Dismiss a toast by ID.
guiDismissToast :: GUIState -> Word32 -> IO ()
guiDismissToast gs tid =
  modifyIORef' (gsToasts gs) (filter (\t -> tnId t /= tid))

-- | Get active (non-expired) toasts, pruning expired ones.
guiGetToasts :: GUIState -> IO [ToastNotification]
guiGetToasts gs = do
  now <- getCurrentTime
  toasts <- readIORef (gsToasts gs)
  let active = filter (\t -> tnExpiry t > now) toasts
  when (length active /= length toasts) $
    writeIORef (gsToasts gs) active
  return active

-- | Add a pending notification and auto-show modal if none active.
guiAddPendingNotif :: GUIState -> PendingNotifType -> Text -> Text
                   -> BS.ByteString -> BS.ByteString -> BS.ByteString -> IO Word32
guiAddPendingNotif gs ntype senderName msg senderData sessionData groupData = do
  now <- getCurrentTime
  nid <- atomicModifyIORef' (gsNextToastId gs) (\n -> (n + 1, n))  -- B2 M1: atomic notif ID
  let notif = PendingNotification
        { pnId          = nid
        , pnType        = ntype
        , pnSenderName  = senderName
        , pnMessage     = msg
        , pnSenderData  = senderData
        , pnSessionData = sessionData
        , pnGroupId     = groupData
        , pnReceivedAt  = now
        }
  atomicModifyIORef' (gsPendingNotifs gs) (\ns -> (ns ++ [notif], ()))  -- B2 M1: atomic append (cross-thread)
  -- Auto-show if no modal active (never an object's offer: 'pendingAutoShows')
  active <- readIORef (gsActiveModal gs)
  case active of
    Nothing | pendingAutoShows ntype -> writeIORef (gsActiveModal gs) (Just nid)
    _ -> pure ()
  -- Log to notification history. Not an object's offer: its toast logs it once, as the parsed
  -- name + place (MessageWiring); logged here too it showed twice, the second with the raw
  -- message and its SLURL (OB5 t0261, Envy 11-03). Not a teleport offer: its toast logs the same
  -- "name: message" line. A teleport or friendship request logs ONLY here, with the sender's own
  -- message; its toast is 'guiAddToastUnlogged'.
  let titleTxt = case ntype of
        PendingTPOffer     -> "Teleport Offer"
        PendingTPRequest   -> "Teleport Request"
        PendingFriend      -> "Friendship Request"
        PendingGroupInvite -> "Group Invitation"
        PendingObjectOffer -> "Object Offer"
  when (ntype /= PendingObjectOffer && ntype /= PendingTPOffer) $
    logNotifyHistory gs now titleTxt (senderName <> ": " <> msg)
  return nid

-- | Dismiss a pending notification and pop the next one into the modal.
guiDismissPendingNotif :: GUIState -> Word32 -> IO ()
guiDismissPendingNotif gs nid = do
  modifyIORef' (gsPendingNotifs gs) (filter (\n -> pnId n /= nid))
  guiPopNextModal gs

-- | Remove the pending notification of this type whose session data matches, and return it.
-- The modal moves on only if it was showing the removed one. Atomic: the UDP thread appends.
guiTakePendingNotif :: GUIState -> PendingNotifType -> BS.ByteString -> IO (Maybe PendingNotification)
guiTakePendingNotif gs ntype sessionData = do
  taken <- atomicModifyIORef' (gsPendingNotifs gs) $ \ns ->
    case break (\n -> pnType n == ntype && pnSessionData n == sessionData) ns of
      (before, n : after) -> (before ++ after, Just n)
      _                   -> (ns, Nothing)
  case taken of
    Just n -> do
      active <- readIORef (gsActiveModal gs)
      when (active == Just (pnId n)) (guiPopNextModal gs)
    Nothing -> pure ()
  return taken

-- | Pop the next pending notification into the active modal slot: the oldest one that opens by
-- itself ('nextAutoModal'). An object's offer waits for the Alerts button.
guiPopNextModal :: GUIState -> IO ()
guiPopNextModal gs = do
  pending <- readIORef (gsPendingNotifs gs)
  writeIORef (gsActiveModal gs) (nextAutoModal [ (pnId n, pnType n) | n <- pending ])

-- | Whether a pending notification of this type opens the modal by itself (on arrival, or when
-- another modal closes). An object's offer never does (Envy 11-03): its toast is the first place,
-- and the Alerts button opens it from the queue ('guiOpenOldestPending').
pendingAutoShows :: PendingNotifType -> Bool
pendingAutoShows t = t /= PendingObjectOffer

-- | The pending notification the modal shows next by itself: the oldest one that auto-shows
-- (the rule and its QC live in the leaf module 'IMD.nextAutoShown').
nextAutoModal :: [(Word32, PendingNotifType)] -> Maybe Word32
nextAutoModal = IMD.nextAutoShown pendingAutoShows

-- | The Alerts button: with something pending, the OLDEST pending notification (an object's offer
-- included) opens in the modal; False when nothing is pending.
guiOpenOldestPending :: GUIState -> IO Bool
guiOpenOldestPending gs = do
  pending <- readIORef (gsPendingNotifs gs)
  case pending of
    (n : _) -> writeIORef (gsActiveModal gs) (Just (pnId n)) >> pure True
    []      -> pure False

-- | Set the currently viewed avatar profile.
guiSetProfile :: GUIState -> AvatarProfile -> IO ()
guiSetProfile gs prof = do
  writeIORef (gsProfile gs) (Just prof)
  atomicModifyIORef' (pssModel (gsPeopleSearch gs)) $ \model ->
    (PeopleModel.cachePeopleProfile (T.pack (apAvatarId prof))
      (PeopleModel.PeopleProfile (T.pack (apBornOn prof)) (T.pack (apAboutText prof))) model,())

-- | Close the profile view.
guiClearProfile :: GUIState -> IO ()
guiClearProfile gs = do
  writeIORef (gsProfile gs) Nothing
  writeIORef (gsProfileEditMode gs) False

-- | Set our own agent UUID (called once at login).
guiSetOurAgentId :: GUIState -> String -> IO ()
guiSetOurAgentId gs aid = do
  writeIORef (gsBalanceKnown gs) False
  writeIORef (gsOurAgentId gs) aid

-- | Enter profile edit mode, populating the edit buffer from current profile.
guiStartProfileEdit :: GUIState -> IO ()
guiStartProfileEdit gs = do
  prof <- readIORef (gsProfile gs)
  case prof of
    Just p -> do
      writeIORef (gsProfileEditAbout gs) (T.pack (apAboutText p))
      writeIORef (gsProfileEditMode gs) True
    Nothing -> pure ()

-- | Cancel profile edit mode.
guiCancelProfileEdit :: GUIState -> IO ()
guiCancelProfileEdit gs = writeIORef (gsProfileEditMode gs) False

-- | Mute an avatar by UUID string: here, in this PC's file and in the account's list on the grid.
guiMuteAvatar :: GUIState -> String -> IO ()
guiMuteAvatar gs uuid = do
  atomicModifyIORef' (gsMutedHere gs) (\(here, freed) -> ((Set.insert uuid here, Set.delete uuid freed), ()))
  atomicModifyIORef' (gsBlockedByAccount gs) (\s -> (Set.insert uuid s, ()))
  atomicModifyIORef' (gsMuted gs) (\s -> (Set.insert uuid s, ()))
  saveMuteList gs
  tellGridMute gs True uuid

tellGridMute :: GUIState -> Bool -> String -> IO ()
tellGridMute gs on uuid = do
  names <- readIORef (gsNameCache gs)
  send <- readIORef (gsMuteToGrid gs)
  send on uuid (maybe T.empty T.pack (Map.lookup uuid names))

-- | The account's own list has loaded: (uuid, name) of everybody it blocks. They join the mutes but not this PC's file
-- (another account may use this PC). Somebody unmuted since the start stays unmuted. Render thread.
guiAddAccountBlocks :: GUIState -> [(String, String)] -> IO ()
guiAddAccountBlocks gs people = do
  (_, freed) <- readIORef (gsMutedHere gs)
  let new = Set.fromList (map fst people) `Set.difference` freed
  atomicModifyIORef' (gsBlockedByAccount gs) (\s -> (Set.union s new, ()))
  atomicModifyIORef' (gsMuted gs) (\s -> (Set.union s new, ()))
  -- The Mute List shows names; a name we already have wins.
  -- Short form, as every other writer of this cache: other viewers may store "someuser Resident".
  let named = Map.fromList [(k, normalizeAvatarName n) | (k, n) <- people, not (null n)]
  atomicModifyIORef' (gsNameCache gs) (\m -> (Map.union m named, ()))

-- | Unmute an avatar by UUID string, in all three places ('guiMuteAvatar').
guiUnmuteAvatar :: GUIState -> String -> IO ()
guiUnmuteAvatar gs uuid = do
  atomicModifyIORef' (gsMutedHere gs) (\(here, freed) -> ((Set.delete uuid here, Set.insert uuid freed), ()))
  atomicModifyIORef' (gsBlockedByAccount gs) (\s -> (Set.delete uuid s, ()))
  atomicModifyIORef' (gsMuted gs) (\s -> (Set.delete uuid s, ()))
  saveMuteList gs
  tellGridMute gs False uuid

-- | Check if an avatar is muted.
guiIsMuted :: GUIState -> String -> IO Bool
guiIsMuted gs uuid = Set.member uuid <$> readIORef (gsMuted gs)

-- | Save this PC's own mutes to disk (not the account's list).
saveMuteList :: GUIState -> IO ()
saveMuteList gs = do
  (muted, _) <- readIORef (gsMutedHere gs)
  let content = unlines (Set.toList muted)
  saveLines "muted_avatars.txt" SFW.EncLocale SFW.NoMkDir $ \putL ->
    putL content
  `catch` \(_ :: SomeException) -> return ()

-- | Load mute list from disk.
loadMuteList :: IO (Set.Set String)
loadMuteList = do
  exists <- doesFileExist "muted_avatars.txt"
  if not exists then return Set.empty
  else do
    content <- withFile "muted_avatars.txt" ReadMode hGetContents'
    let uuids = filter (not . null) (lines content)
    return (Set.fromList uuids)
  `catch` \(_ :: SomeException) -> return Set.empty

-- | Open context menu at mouse position.
guiOpenContextMenu :: GUIState -> ContextMenuData -> IO ()
guiOpenContextMenu gs cm = writeIORef (gsContextMenu gs) (Just cm)

-- | The ObjectPropertiesFamily reply for object @lid@ (recv thread): mark the open menu as
-- being on one of OUR objects, and give it the object's name (a first-seen object opens as
-- "(unknown)"; an avatar menu keeps its avatar name). Only a menu still open on that same
-- object changes; a menu closed or re-opened elsewhere meanwhile is left alone (never
-- re-opened). The record is built and forced before the swap ('atomicModifyIORefForced_';
-- both fields are strict), so the render thread never reads a thunk this thread is also forcing.
guiSetContextMenuOwned :: GUIState -> Word32 -> Bool -> Bool -> String -> IO ()
guiSetContextMenuOwned gs lid owned canCopy name =
  atomicModifyIORefForced_ (gsContextMenu gs) $ \m -> case m of
    Just cm | cmLocalID cm == lid ->
      let nm = if null name || cmObjType cm == T.pack "Avatar" then cmName cm else T.pack name
      in if cmOwnedBySelf cm == owned && cmCanCopy cm == canCopy && nm == cmName cm
           then m
           else Just $! cm { cmOwnedBySelf = owned, cmCanCopy = canCopy, cmName = nm }
    other -> other

-- | Duet 81: a tip-jar click opens the Pay window at once, often before the object's name is
-- known ("(unknown)"). Its ObjectPropertiesFamily reply (recv thread) names it here: only a
-- window still open on that same object, only while it shows no real name, and never for a
-- person (their window opens with the resolved avatar name). Built + forced before the swap,
-- like 'guiSetContextMenuOwned', so the render thread never reads a thunk this thread forces.
guiSetPayDialogName :: GUIState -> String -> String -> IO ()
guiSetPayDialogName gs uuidStr name =
  atomicModifyIORefForced_ (gsPayDialog gs) $ \m -> case m of
    Just pd -> Just $! payDialogNamed uuidStr name pd
    Nothing -> Nothing

-- | The pure rule behind 'guiSetPayDialogName'.
{-# INLINE payDialogNamed #-}
payDialogNamed :: String -> String -> PayDialogData -> PayDialogData
payDialogNamed uuidStr name pd
  | null name || pdIsAvatar pd = pd
  | uuidToString (pdTargetUUID pd) /= uuidStr = pd
  | pdTargetName pd /= T.pack "(unknown)" && not (T.null (pdTargetName pd)) = pd
  | otherwise = pd { pdTargetName = T.pack name }

-- | Close context menu.
guiCloseContextMenu :: GUIState -> IO ()
guiCloseContextMenu gs = do
  writeIORef (gsContextMenu gs) Nothing
  writeIORef (gsInvContextMenu gs) Nothing

-- | Cache an object name by UUID string.
guiCacheObjectName :: GUIState -> String -> Text -> IO ()
guiCacheObjectName gs uuidStr name =
  modifyIORef' (gsObjectNames gs) $ Map.insert uuidStr name

-- | Look up a cached object name.
guiLookupObjectName :: GUIState -> String -> IO (Maybe Text)
guiLookupObjectName gs uuidStr = do
  cache <- readIORef (gsObjectNames gs)
  return $ Map.lookup uuidStr cache

-- | Update sim stats from SimStats message.
guiUpdateSimStats :: GUIState -> Float -> Float -> Float -> Int -> Int -> IO ()
guiUpdateSimStats gs simF physF tdil scripts objects = do
  writeIORef (gsSimFPS gs) simF
  writeIORef (gsPhysFPS gs) physF
  writeIORef (gsTimeDilation gs) tdil
  writeIORef (gsActiveScripts gs) scripts
  writeIORef (gsActiveObjects gs) objects

-- | Call every frame with current stats. Updates rates once per second.
updateNetRates :: NetRateState -> (Int, Int, Int, Int) -> IO ()
updateNetRates nr currentStats@(pr, ps, br, bs) = do
  now <- getCurrentTime
  lastT <- readIORef (nrLastTime nr)
  let elapsed = realToFrac (diffUTCTime now lastT) :: Float
  when (elapsed >= 1.0) $ do
    (prevPR, prevPS, prevBR, prevBS) <- readIORef (nrLastStats nr)
    let dt = max 1.0 elapsed
        pktR = round (fromIntegral (pr - prevPR) / dt)
        pktS = round (fromIntegral (ps - prevPS) / dt)
        bytR = round (fromIntegral (br - prevBR) / dt)
        bytS = round (fromIntegral (bs - prevBS) / dt)
    writeIORef (nrPktsPerSec nr) (pktR, pktS)
    writeIORef (nrBytesPerSec nr) (bytR, bytS)
    writeIORef (nrLastTime nr) now
    writeIORef (nrLastStats nr) currentStats

-- | Save panel open/close state to file. One line per panel: Name=True/False
-- | Panels that always persist their open state (UI chrome), independent of
-- docking. Everything else persists ONLY while docked (see savePanelState).
savePanelState :: GUIState -> FilePath -> IO ()
savePanelState gs path = do
  dockedIds <- getDockedPanelIds
  let engineDocked = Set.fromList
        [ name | dockedId <- dockedIds, Just name <- [panelNameFromToggleId dockedId] ]
  writePanelState gs engineDocked path

-- | In-process persistence entry point. It deliberately has no engine query;
-- isolated gate cases persist from the Haskell DockLayout they just exercised.
{-# INLINE savePanelStateSnapshot #-}
savePanelStateSnapshot :: GUIState -> FilePath -> IO ()
savePanelStateSnapshot gs = writePanelState gs Set.empty

writePanelState :: GUIState -> Set.Set Text -> FilePath -> IO ()
writePanelState gs additionalDocked path = do
  panels <- readIORef (gsPanelOpen gs)
  dockLayout <- readIORef (gsDockLayout gs)
  let cornerDocked = Set.fromList (Map.elems (dlSlots dockLayout))
      dockedKeys = Set.union additionalDocked cornerDocked
      knownPanels = Set.fromList PanelSpec.panelStateNames
      persisted key isOpen = isOpen && case PanelSpec.panelPersistenceFor key of
        PanelSpec.ChromeOpen -> True
        PanelSpec.DockedOpenOnly -> key `Set.member` dockedKeys
        PanelSpec.Never -> False
  saveLines path SFW.EncLocale SFW.NoMkDir $ \putL ->
    mapM_ (\(key, isOpen) ->
      putL (T.unpack key ++ "=" ++ show (persisted key isOpen)))
      (Map.toList (Map.restrictKeys panels knownPanels))

-- | Load panel open/close state from file. Returns defaults on missing/corrupt file.
loadPanelState :: FilePath -> IO (Map.Map Text Bool)
loadPanelState path = do
  exists <- doesFileExist path
  -- Restore the saved open-state as-is. Floating-vs-docked suppression is handled
  -- at SAVE time (savePanelState): only chrome + docked panels were written open,
  -- so floating windows are already False here and docked panels reopen + re-dock
  -- via ImGui's imgui.ini. (yeuph 2026-06-20)
  if not exists
    then return PanelSpec.defaultPanelState
    else (do
      contents <- withFile path ReadMode hGetContents'
      let entries = map parseLine (lines contents)
          knownPanels = Set.fromList PanelSpec.panelStateNames
          loaded = Map.fromList
            [(key, value) | Just (key, value) <- entries, key `Set.member` knownPanels]
      return $ Map.union loaded PanelSpec.defaultPanelState
      ) `catch` \(_ :: SomeException) -> return PanelSpec.defaultPanelState
  where
    parseLine line = case break (== '=') line of
      (name, '=':rest) -> case rest of
        "True"  -> Just (T.pack name, True)
        "False" -> Just (T.pack name, False)
        _       -> Nothing
      _ -> Nothing

-- SHADOW-QUALITY SLIDER (2026-08-04): the single mapping between the GUI tier index
-- and the shadow map edge in texels. Both directions live here so the Graphics panel
-- and the startup apply cannot drift apart on what "tier 2" means.
--
-- The engine speaks TEXELS, not tier indices, deliberately: it already had an
-- env-var contract (OPENGIRL_SHADOW_RES=1024|2048|4096) in those units, and keeping
-- one unit across the FFI boundary means the env path and the GUI path cannot
-- disagree about the same number.

-- | GUI tier index (0..3) -> shadow map edge in texels. Out-of-range clamps to Medium.
{-# INLINE shadowTierTexels #-}
shadowTierTexels :: Int -> Word32
shadowTierTexels 0 = 1024
shadowTierTexels 1 = 2048
shadowTierTexels 2 = 4096
shadowTierTexels 3 = 8192
shadowTierTexels _ = 2048

-- | Shadow map edge in texels -> GUI tier index. Anything unrecognised (including 0,
-- which is what the engine returns before it is up) maps to Medium, the default tier.
{-# INLINE shadowTexelsToTier #-}
shadowTexelsToTier :: Word32 -> Int
shadowTexelsToTier 1024 = 0
shadowTexelsToTier 2048 = 1
shadowTexelsToTier 4096 = 2
shadowTexelsToTier 8192 = 3
shadowTexelsToTier _    = 1

-- | Persisted scene-render height. The native window/present extent remains
-- independent; widths for fixed-height modes are derived from its live aspect.
-- Render720p (Route B, 2026-11-19): the weak-graphics-card step. It is appended LAST
-- so the combo indexes 0/1/2 of the older values do not move; the saved value is
-- the NAME ('renderResolutionName'), never the index.
data RenderResolution = RenderNative | Render1440p | Render1080p | Render720p
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

renderResolutionHeight :: RenderResolution -> Word32
renderResolutionHeight RenderNative = 0
renderResolutionHeight Render1440p  = 1440
renderResolutionHeight Render1080p  = 1080
renderResolutionHeight Render720p   = 720

renderResolutionIndex :: RenderResolution -> Int
renderResolutionIndex = fromEnum

renderResolutionFromIndex :: Int -> RenderResolution
renderResolutionFromIndex 1 = Render1440p
renderResolutionFromIndex 2 = Render1080p
renderResolutionFromIndex 3 = Render720p
renderResolutionFromIndex _ = RenderNative

-- | The one spelling of each value: preferences.txt ("RenderResolution="), the
-- [RENDER-RES] stdout line and the Graphics log. The first three names are the
-- pre-720p spellings, byte for byte, so an older preferences.txt still loads
-- (ui-status-dispatch-selftest checks it).
renderResolutionName :: RenderResolution -> String
renderResolutionName RenderNative = "Native"
renderResolutionName Render1440p  = "1440p"
renderResolutionName Render1080p  = "1080p"
renderResolutionName Render720p   = "720p"

-- | Inverse of 'renderResolutionName'. An unknown name is Nothing, and the
-- loader then keeps the default (Native) rather than failing.
renderResolutionFromName :: String -> Maybe RenderResolution
renderResolutionFromName s =
  lookup s [ (renderResolutionName r, r) | r <- [minBound .. maxBound] ]

renderResolutionExtent :: (Float, Float) -> RenderResolution -> (Int, Int)
renderResolutionExtent (displayW, displayH) choice =
  case choice of
    RenderNative -> (max 1 (round displayW), max 1 (round displayH))
    _ -> let h = fromIntegral (renderResolutionHeight choice) :: Double
             aspect = if displayH > 0
                        then realToFrac displayW / realToFrac displayH
                        else 16 / 9
         in (max 1 (round (h * aspect)), round h)

-- | The world-sound / parcel-music mute default ('newGUIState', and what Preferences >
-- Reset to Defaults restores). [DEVTOOLS] compile-time, by flavor: True in the dev flavor
-- (fleet boxes run sessions around the clock), False in the user flavor (Yeuph 2026-11-13:
-- sound and music ON by default for people).
soundMutedByDefault :: Bool
#ifdef BG_DEV_TOOLS
soundMutedByDefault = True
#else
soundMutedByDefault = False
#endif
{-# INLINE soundMutedByDefault #-}

-- | Save user preferences to file.
savePreferences :: GUIState -> FilePath -> IO ()
savePreferences gs path = do
  flushCameraWallConfig (camWallKnobsRef gs) (camWallConfigDirtyRef gs)
  flushGraphicsConfig (gfxKnobsRef gs) (gfxConfigDirtyRef gs)
  dd <- readIORef (gsDrawDistance gs)
  wm <- readIORef (gsWorldSoundMuted gs)
  mm <- readIORef (gsParcelMusicMuted gs)
  ts <- readIORef (gsShowTimestamps gs)
  busyMsg <- readIORef (gsBusyMessage gs)
  td <- readIORef (gsToastDuration gs)
  (saveLines path SFW.EncLocale SFW.NoMkDir $ \putL -> do
    putL $ "DrawDistance=" ++ show dd
    putL $ "WorldSoundMuted=" ++ show wm
    putL $ "ParcelMusicMuted=" ++ show mm
    putL "SoundPrefsV=2"   -- see loadPreferences: the two keys above are a choice only next to this marker
    putL $ "ShowTimestamps=" ++ show ts
    putL $ "BusyMessage=" ++ T.unpack busyMsg
    putL $ "ToastDuration=" ++ show td
    away <- readIORef (gsAwayMode gs)
    putL $ "AwayMode=" ++ show away
    chatLog <- readIORef (gsChatLogEnabled gs)
    putL $ "ChatLogEnabled=" ++ show chatLog
    autoDecObj <- readIORef (gsAutoDeclineObjects gs)
    putL $ "AutoDeclineObjects=" ++ show autoDecObj
    autoDecGrp <- readIORef (gsAutoDeclineGroupInvites gs)
    putL $ "AutoDeclineGroupInvites=" ++ show autoDecGrp
    chatFont <- readIORef (gsChatFontScale gs)
    putL $ "ChatFontScale=" ++ show chatFont
    showNameTags <- readIORef (gsShowNameTags gs)
    putL $ "ShowNameTags=" ++ show showNameTags
    faceCamStanding <- readIORef (gsFaceCameraStanding gs)
    putL $ "FaceCameraWhileStanding=" ++ show faceCamStanding
    maxBw <- readIORef (gsMaxBandwidth gs)
    putL $ "MaxBandwidth=" ++ show maxBw
    autoAfk <- readIORef (gsAutoAfkMinutes gs)
    putL $ "AutoAfkMinutes=" ++ show autoAfk
    chatOvl <- readIORef (gsChatOverlay gs)
    putL $ "ChatOverlay=" ++ show chatOvl
    chatOvlLines <- readIORef (gsChatOverlayLines gs)
    putL $ "ChatOverlayLines=" ++ show chatOvlLines
    ssaoOn <- readIORef (gsSSAOEnabled gs)
    putL $ "SSAOEnabled=" ++ show ssaoOn
    ssaoQual <- readIORef (gsSSAOQuality gs)
    putL $ "SSAOQuality=" ++ show ssaoQual
    sharpMaps <- readIORef (gsSharpMaps gs)
    putL $ "SharpMaterialMaps=" ++ show sharpMaps
    -- Only persist a RESOLVED shadow tier. Writing the -1 sentinel would turn
    -- "never touched, follow the engine/env" into a saved preference on the next
    -- launch, which is exactly the stale-value trap the avatar-budget slider hit.
    shadowQual <- readIORef (gsShadowQuality gs)
    when (shadowQual >= 0) $ putL $ "ShadowQuality=" ++ show shadowQual
    waterQual <- readIORef (gsWaterQuality gs)
    putL $ "WaterQuality=" ++ show waterQual
    -- [SHADOWS-OFF] written ONLY when explicit (loaded from the file, an "Off" pick, or a tier pick made while
    -- Off). Writing the default would turn "never touched" into a saved choice on the first clean exit, and a
    -- later per-device default could no longer tell the two apart (the avatar-budget trap above).
    shadowsOff <- readIORef (gsShadowsOff gs)
    case shadowsOff of
      Just b  -> putL $ "ShadowsOff=" ++ show b
      Nothing -> pure ()
    rtShad <- readIORef (gsRTShadowsEnabled gs)
    putL $ "RTShadowsEnabled=" ++ show rtShad
    rtRefl <- readIORef (gsRTReflectionsEnabled gs)
    putL $ "RTReflectionsEnabled=" ++ show rtRefl
    upscaleOn <- readIORef (gsUpscaleEnabled gs)
    putL $ "UpscaleEnabled=" ++ show upscaleOn
    upscaleSharp <- readIORef (gsUpscaleSharpness gs)
    putL $ "UpscaleSharpness=" ++ show upscaleSharp
    renderRes <- readIORef (gsRenderResolution gs)
    putL $ "RenderResolution=" ++ renderResolutionName renderRes
    musicVol <- readIORef (gsMusicVolume gs)
    putL $ "MusicVolume=" ++ show musicVol
    masterVol <- readIORef (gsMasterVolume gs)
    putL $ "MasterVolume=" ++ show masterVol
    sfxVol <- readIORef (gsSfxVolume gs)
    putL $ "SfxVolume=" ++ show sfxVol
    onAirNotify <- readIORef (djChatNotify (gsDJ gs))
    putL $ "OnAirChatNotify=" ++ show onAirNotify
    skyP <- readIORef (gsSkyPreset gs)
    putL $ "SkyPreset=" ++ show skyP
    chatFilt <- readIORef (gsChatFilter gs)
    putL $ "ChatFilter=" ++ show chatFilt
    -- The USER's own setting, never an env override's (Envy ruling 11-04; AvatarBudget.hs).
    avB <- AvBudget.readAvBudgetUserN
    putL $ "AvatarBudget=" ++ show avB
    ) `catch` \(_ :: SomeException) -> pure ()

-- | Load user preferences from file and apply to GUIState.
loadPreferences :: GUIState -> FilePath -> IO ()
loadPreferences gs path = do
  -- [SMALLFILE-WRITER] read-through: /importprefs may read a backup whose export is still queued.
  mContents <- SFW.swReadString path
  case mContents of
   Nothing -> pure ()
   Just contents -> (do
    let entries = Map.fromList [(k, v) | line <- lines contents
                               , let (k, rest) = break (== '=') line
                               , '=':v <- [rest]]
    case Map.lookup "DrawDistance" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsDrawDistance gs) d; _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "AvatarBudget" entries of
      Just s -> case reads s of
        { [(n, _)] | n >= (0 :: Int) -> AvBudget.setAvBudgetNFromSaved n; _ -> pure () }
      Nothing -> pure ()
    -- [SOUND-PREFS-V2] 2026-11-13: builds before 'soundMutedByDefault' wrote WorldSoundMuted=True /
    -- ParcelMusicMuted=True on EVERY save (the forced 08-16 default, not a choice), and the installer upgrades
    -- in place keeping preferences.txt. So the two keys count only in a file written next to SoundPrefsV=2
    -- (savePreferences); an older file keeps the flavor default, and the next save records the real state.
    when (Map.lookup "SoundPrefsV" entries == Just "2") $ do
      case Map.lookup "WorldSoundMuted" entries of
        Just "True"  -> writeIORef (gsWorldSoundMuted gs) True
        Just "False" -> writeIORef (gsWorldSoundMuted gs) False
        _ -> pure ()
      case Map.lookup "ParcelMusicMuted" entries of
        Just "True"  -> writeIORef (gsParcelMusicMuted gs) True
        Just "False" -> writeIORef (gsParcelMusicMuted gs) False
        _ -> pure ()
    case Map.lookup "ShowTimestamps" entries of
      Just "True"  -> writeIORef (gsShowTimestamps gs) True
      Just "False" -> writeIORef (gsShowTimestamps gs) False
      _ -> pure ()
    -- [BUSY-START] Busy mode itself is neither saved nor read back: it is off after every start, as in Linden's viewer.
    -- This file serves every account of the folder: read back, a "BusyMode=True" (0.7.3 and older wrote it) answered the
    -- friends of the account that signed in next, by itself. The text below stays the user's.
    case Map.lookup "BusyMessage" entries of
      Just s  -> writeIORef (gsBusyMessage gs) (T.pack s)
      Nothing -> pure ()
    case Map.lookup "ToastDuration" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsToastDuration gs) d; _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "AwayMode" entries of
      Just "True"  -> writeIORef (gsAwayMode gs) True
      Just "False" -> writeIORef (gsAwayMode gs) False
      _ -> pure ()
    case Map.lookup "ChatLogEnabled" entries of
      Just "True"  -> writeIORef (gsChatLogEnabled gs) True
      Just "False" -> writeIORef (gsChatLogEnabled gs) False
      _ -> pure ()
    case Map.lookup "AutoDeclineObjects" entries of
      Just "True"  -> writeIORef (gsAutoDeclineObjects gs) True
      Just "False" -> writeIORef (gsAutoDeclineObjects gs) False
      _ -> pure ()
    case Map.lookup "AutoDeclineGroupInvites" entries of
      Just "True"  -> writeIORef (gsAutoDeclineGroupInvites gs) True
      Just "False" -> writeIORef (gsAutoDeclineGroupInvites gs) False
      _ -> pure ()
    case Map.lookup "ChatFontScale" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsChatFontScale gs) d; _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "ShowNameTags" entries of
      Just "True"  -> writeIORef (gsShowNameTags gs) True
      Just "False" -> writeIORef (gsShowNameTags gs) False
      _ -> pure ()
    case Map.lookup "FaceCameraWhileStanding" entries of
      Just "True"  -> writeIORef (gsFaceCameraStanding gs) True
      Just "False" -> writeIORef (gsFaceCameraStanding gs) False
      _ -> pure ()
    case Map.lookup "MaxBandwidth" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsMaxBandwidth gs) d; _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "AutoAfkMinutes" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsAutoAfkMinutes gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "ChatOverlay" entries of
      Just "True"  -> writeIORef (gsChatOverlay gs) True
      Just "False" -> writeIORef (gsChatOverlay gs) False
      _ -> pure ()
    case Map.lookup "ChatOverlayLines" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsChatOverlayLines gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "SSAOEnabled" entries of
      Just "True"  -> writeIORef (gsSSAOEnabled gs) True
      Just "False" -> writeIORef (gsSSAOEnabled gs) False
      _ -> pure ()
    case Map.lookup "SSAOQuality" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsSSAOQuality gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    -- MAT S3: absent key = Auto (the default). The live mode follows at once.
    case Map.lookup "SharpMaterialMaps" entries of
      Just s -> case reads s of
        { [(d, _)] | d >= 0 && d <= 2 -> writeIORef (gsSharpMaps gs) (d :: Int) >> setMapSharpSetting (mapSharpSettingFromInt d)
        ; _ -> pure () }
      Nothing -> pure ()
    -- Absent key leaves the -1 sentinel in place, so startup follows the engine.
    case Map.lookup "ShadowQuality" entries of
      Just s -> case reads s of
        { [(d, _)] | d >= 0 && d <= 3 -> writeIORef (gsShadowQuality gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "WaterQuality" entries of   -- a file from before has no such line: Standard
      Just s -> case reads s of
        { [(d, _)] | d >= 1 && d <= 2 -> writeIORef (gsWaterQuality gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "ShadowsOff" entries of
      Just "True"  -> writeIORef (gsShadowsOff gs) (Just True)
      Just "False" -> writeIORef (gsShadowsOff gs) (Just False)
      _            -> pure ()
    case Map.lookup "RTShadowsEnabled" entries of
      Just "True"  -> writeIORef (gsRTShadowsEnabled gs) True
      Just "False" -> writeIORef (gsRTShadowsEnabled gs) False
      _ -> pure ()
    case Map.lookup "RTReflectionsEnabled" entries of
      Just "True"  -> writeIORef (gsRTReflectionsEnabled gs) True
      Just "False" -> writeIORef (gsRTReflectionsEnabled gs) False
      _ -> pure ()
    case Map.lookup "UpscaleEnabled" entries of
      Just "True"  -> writeIORef (gsUpscaleEnabled gs) True
      Just "False" -> writeIORef (gsUpscaleEnabled gs) False
      _ -> pure ()
    case Map.lookup "UpscaleSharpness" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsUpscaleSharpness gs) (d :: Float); _ -> pure () }
      Nothing -> pure ()
    -- An unknown name (e.g. a newer build's value read by this one) keeps the
    -- default Native: Nothing -> pure (), never an error.
    case Map.lookup "RenderResolution" entries >>= renderResolutionFromName of
      Just r  -> writeIORef (gsRenderResolution gs) r
      Nothing -> pure ()
    case Map.lookup "MusicVolume" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsMusicVolume gs) (d :: Float); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "MasterVolume" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsMasterVolume gs) (d :: Float); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "SfxVolume" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsSfxVolume gs) (d :: Float); _ -> pure () }
      Nothing -> pure ()
    -- Absent = the default (True). Only an explicit False turns the chat line off.
    case Map.lookup "OnAirChatNotify" entries of
      Just "True"  -> writeIORef (djChatNotify (gsDJ gs)) True
      Just "False" -> writeIORef (djChatNotify (gsDJ gs)) False
      _ -> pure ()
    case Map.lookup "SkyPreset" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsSkyPreset gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    case Map.lookup "ChatFilter" entries of
      Just s -> case reads s of { [(d, _)] -> writeIORef (gsChatFilter gs) (d :: Int); _ -> pure () }
      Nothing -> pure ()
    ) `catch` \(_ :: SomeException) -> pure ()
  -- 2026-07-26 (yeuph): announce the EFFECTIVE Full-Detail-Avatars budget and WHICH
  -- source won, unconditionally (outside the 'when exists' -- a missing/unreadable
  -- preferences file is exactly the case that used to announce nothing). The default
  -- is unlimited; the only ways to launch at partial detail are a saved slider
  -- position or an explicit OPENGIRL_AV_BUDGET, and both now say so in the log. This
  -- is the silent-default lesson applied: a setting that governs what yeuph SEES must
  -- never be inferred from the absence of a line.
  AvBudget.announceAvBudgetEffective

-- | Open the pay dialog for a target.
guiOpenPayDialog :: GUIState -> LLUUID -> Text -> Bool -> IO ()
guiOpenPayDialog gs uuid name isAv = guiOpenPayDialogWith gs uuid name isAv ""
{-# INLINE guiOpenPayDialog #-}

-- | Open the pay dialog with @prefill@ in the amount box (/pay N, P4; "" = empty). A person: the standard buttons and
-- the box at once. An object: nothing to pay with until its first PayPriceReply (P3; the caller sends the
-- RequestPayPrice, counted here as ask 1). Its buttons start their 0.7 s anew: paid, and opened again for the same jar
-- before a picture without the window was drawn, they would still count from the last time. Render thread.
guiOpenPayDialogWith :: GUIState -> LLUUID -> Text -> Bool -> Text -> IO ()
guiOpenPayDialogWith gs uuid name isAv prefill = do
  now <- getMonotonicTime
  modifyIORef' (gsPayShown gs) (\m -> foldr Map.delete m payButtonIds)
  atomicWriteIORef (gsPayDialog gs) $ Just PayDialogData
    { pdTargetUUID = uuid
    , pdTargetName = name
    , pdIsAvatar   = isAv
    , pdAmount     = ""
    , pdButtons    = if isAv then PayPrice.avatarPayButtons else []
    , pdAwaitingPrice = not isAv
    , pdShowAmount = isAv
    , pdPrefill    = Just prefill   -- the engine's box outlives the window: never start with the last payee's text
    , pdReplyFill  = Nothing
    , pdPriceAsks  = if isAv then 0 else 1
    , pdAskedAt    = now
    , pdNoReply    = False
    , pdAsk        = Nothing
    , pdShownPay   = Nothing
    }

-- | Apply an object's PayPriceReply to the open Pay window: only its FIRST reply, only for that object (P1: a late or
-- repeated reply changes nothing). Called from the UDP thread, so it only rewrites the dialog record (atomically); the
-- render thread moves the default into the engine's box, and only while the box is blank.
guiApplyPayPrice :: GUIState -> PayPrice.PayPrice -> IO Bool
guiApplyPayPrice gs pp =
  atomicModifyIORef' (gsPayDialog gs) $ \mpd -> case mpd of
    Just pd | not (pdIsAvatar pd) && pdAwaitingPrice pd && pdTargetUUID pd == PayPrice.ppObjectID pp ->
      let field = PayPrice.objectAmountField (PayPrice.ppDefault pp)
          pd' = pd { pdButtons = PayPrice.objectPayButtons (PayPrice.ppButtons pp)
                   , pdAwaitingPrice = False
                   , pdShowAmount = field /= PayPrice.AmountHidden
                   , pdReplyFill = case field of
                       PayPrice.AmountPrefill d -> Just (T.pack (show d))
                       _                        -> Nothing
                   , pdPrefill = if field == PayPrice.AmountHidden then Just "" else pdPrefill pd
                   }
      in (Just pd', True)
    other -> (other, False)

-- | P3, one step of an object's wait for its reply at monotonic time @now@ (render thread, every frame; a plain read
-- when no object window is waiting). Returns the transition it made: 'PayPrice.PriceAskAgain' (the caller sends ONE more
-- RequestPayPrice) or 'PayPrice.PriceGiveUp' (the window now says the object sent no amounts, no free box).
guiPayPriceStep :: GUIState -> Double -> IO (Maybe (PayPrice.PriceWait, LLUUID))
guiPayPriceStep gs now = do
  cur <- readIORef (gsPayDialog gs)
  case cur of
    Just pd0 | pdAwaitingPrice pd0 && not (pdIsAvatar pd0)
             , PayPrice.priceWaitStep (pdPriceAsks pd0) (now - pdAskedAt pd0) /= PayPrice.PriceKeepWaiting ->
      atomicModifyIORef' (gsPayDialog gs) $ \mpd -> case mpd of
        Just pd | pdAwaitingPrice pd && not (pdIsAvatar pd) ->
          case PayPrice.priceWaitStep (pdPriceAsks pd) (now - pdAskedAt pd) of
            PayPrice.PriceKeepWaiting -> (mpd, Nothing)
            PayPrice.PriceAskAgain ->
              (Just pd { pdPriceAsks = pdPriceAsks pd + 1, pdAskedAt = now }, Just (PayPrice.PriceAskAgain, pdTargetUUID pd))
            PayPrice.PriceGiveUp ->
              (Just pd { pdAwaitingPrice = False, pdNoReply = True, pdShowAmount = False, pdButtons = [], pdPrefill = Just "" }
              , Just (PayPrice.PriceGiveUp, pdTargetUUID pd))
        _ -> (mpd, Nothing)
    _ -> pure Nothing

-- | Close the pay dialog.
guiClosePayDialog :: GUIState -> IO ()
guiClosePayDialog gs = writeIORef (gsPayDialog gs) Nothing

-- | Toggle world sound mute. Returns new muted state.
guiToggleSoundMuted :: GUIState -> IO Bool
guiToggleSoundMuted gs = do
  modifyIORef' (gsWorldSoundMuted gs) not
  readIORef (gsWorldSoundMuted gs)

-- | Toggle parcel music mute. Returns new muted state.
guiToggleMusicMuted :: GUIState -> IO Bool
guiToggleMusicMuted gs = do
  modifyIORef' (gsParcelMusicMuted gs) not
  readIORef (gsParcelMusicMuted gs)

-- | Landmarks: the /rename chat command is still coming soon (a row's Rename covers it). It says so
-- in one plain line, never a silent no-op. Saving is 'guiLandmarkCreateHere'.
guiLandmarkEditComingSoon :: GUIState -> String -> IO ()
guiLandmarkEditComingSoon gs what =
  guiAddChat gs "[Landmarks]" (what ++ " landmarks in your account is coming soon.") 0

-- | Landmarks S3: save a landmark HERE, in the account's Landmarks folder (/landmark, /lm, the
-- status-bar LM+). The name is queued; InventoryHandler.handleInventoryEvents sends it (it holds the
-- UDP config) and shows "Couldn't confirm the landmark ... was saved" for a create with no reply after
-- 30 s (a late reply still creates it, so the line never says it failed).
-- An empty name takes the region's name.
guiLandmarkCreateHere :: GUIState -> String -> IO ()
guiLandmarkCreateHere gs typed = do
  region <- T.strip <$> readIORef (gsRegionNameCache gs)
  let name = case T.unpack (T.strip (T.pack typed)) of
        "" -> if T.null region then "Landmark" else T.unpack region
        n -> n
  modifyIORef' (gsLandmarkCreateReq gs) (++ [name])
  guiAddChat gs "[Landmarks]" ("Saving landmark \"" ++ name ++ "\" here...") 0

-- | The old dev-box bookmark file. Landmarks C1 (Envy's call B, 2026-11-04): it is READ
-- ONCE at start, only if it exists, inside a catch, and NEVER written, by
-- 'loadOldLocalBookmarks' only. The panel shows it as a collapsed "Old local bookmarks"
-- section. On a tester's PC the file does not exist, so the section never shows. The
-- gate (test/Gate "landmarks") fails on any other use of this path or of this name.
oldLocalBookmarksPath :: IO FilePath
oldLocalBookmarksPath = (</> "landmarks.txt") <$> DevRoot.getDevRoot

-- | Read the old bookmark file (read-only, guarded). Missing or unreadable = [].
-- The list is forced here, so no thunk of it reaches the render thread.
loadOldLocalBookmarks :: IO [Landmark]
loadOldLocalBookmarks = do
  oldPath <- oldLocalBookmarksPath
  exists <- doesFileExist oldPath `catch` \(_ :: SomeException) -> pure False
  if not exists
    then pure []
    else (do
      contents <- withFile oldPath ReadMode hGetContents'
      let lms = [ lm | line <- lines contents
                      , lm <- case splitOn '|' line of
                          [n, reg, sx, sy, sz, cat] ->
                            case (readMaybe sx, readMaybe sy, readMaybe sz) of
                              (Just x, Just y, Just z) ->
                                [Landmark (T.pack n) (T.pack reg) x y z (T.pack cat)]
                              _ -> []
                          [n, reg, sx, sy, sz] ->
                            case (readMaybe sx, readMaybe sy, readMaybe sz) of
                              (Just x, Just y, Just z) ->
                                [Landmark (T.pack n) (T.pack reg) x y z ""]
                              _ -> []
                          _ -> []
                      ]
          n = foldr (\lm acc -> lm `seq` acc + 1) (0 :: Int) lms
      n `seq` pure lms
      ) `catch` \(_ :: SomeException) -> pure []

-- | Split a string on a character delimiter.
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])  -> [a]
  (a, _:b) -> a : splitOn c b

maxTeleportHistory :: Int
maxTeleportHistory = 50

-- | Add a teleport to history.
guiAddTeleportHistory :: GUIState -> Text -> Float -> Float -> Float -> IO ()
guiAddTeleportHistory gs region x y z = do
  now <- getCurrentTime
  let ts = liveTimeText now
      entry = TeleportEntry region x y z ts
  modifyIORef' (gsTeleportHistory gs) $ \h ->
    let h' = h |> entry
    in if Seq.length h' > maxTeleportHistory then Seq.drop 1 h' else h'
  -- Persist to file
  history <- readIORef (gsTeleportHistory gs)
  saveTeleportHistory "tp_history.txt" (toList history)

-- | Save teleport history to file.
saveTeleportHistory :: FilePath -> [TeleportEntry] -> IO ()
saveTeleportHistory path entries =
  (saveLines path SFW.EncLocale SFW.NoMkDir $ \putL ->
    mapM_ (\te -> putL $ T.unpack (teRegion te) ++ "|"
                              ++ show (teX te) ++ "|"
                              ++ show (teY te) ++ "|"
                              ++ show (teZ te) ++ "|"
                              ++ T.unpack (timeToFile (teTime te))) entries
  ) `catch` \(_ :: SomeException) -> pure ()

-- | Load teleport history from file.
loadTeleportHistory :: FilePath -> IO (IORef (Seq TeleportEntry))
loadTeleportHistory path = do
  exists <- doesFileExist path
  if not exists
    then newIORef Seq.empty
    else (do
      contents <- withFile path ReadMode hGetContents'
      let entries = [ te | line <- lines contents
                         , te <- case splitOn '|' line of
                             [reg, sx, sy, sz, ts] ->
                               case (readMaybe sx, readMaybe sy, readMaybe sz) of
                                 (Just x, Just y, Just z) ->
                                   [TeleportEntry (T.pack reg) x y z (timeFromFile (T.pack ts))]
                                 _ -> []
                             _ -> []
                         ]
      newIORef (Seq.fromList $ take maxTeleportHistory entries)
      ) `catch` \(_ :: SomeException) -> newIORef Seq.empty

-- | Friends list in render order: online (filtered) then offline (filtered),
-- honouring the search needle + online-only toggle. SINGLE SOURCE OF TRUTH for
-- renderFriends AND the friend-action dispatch handlers (H13). Without it, the
-- handlers indexed the UNFILTERED @Map.toList friends@ while render indexed the
-- FILTERED list, so an active search filter made IM/Profile/TP/Remove act on the
-- wrong friend (Remove = wrong-friend deletion). Both sides now derive the row
-- order from here, so the button index always matches the displayed row.
friendsRenderOrder :: Map.Map String FriendInfo -> Text -> Bool -> [(String, FriendInfo)]
friendsRenderOrder friends searchText onlineOnly =
  let allFriends = Map.toList friends
      needle = T.toLower searchText
      matches (_, fi) = T.null needle || T.isInfixOf needle (T.toLower (fiName fi))
      online  = filter matches [(k, fi) | (k, fi) <- allFriends, fiOnline fi]
      offline = if onlineOnly then []
                else filter matches [(k, fi) | (k, fi) <- allFriends, not (fiOnline fi)]
  in online ++ offline

-- | Groups panel rows in render order: by name, the ones the search text matches. As with 'friendsRenderOrder', the
-- panel and every row button read this one list, so a click acts on the group drawn on that row.
groupsRenderOrder :: [GroupInfo] -> Text -> [GroupInfo]
groupsRenderOrder groups searchText =
  let needle = T.toLower searchText
      matches gi = T.null needle
                   || T.isInfixOf needle (T.toLower (T.pack (giName gi)))
                   || T.isInfixOf needle (T.toLower (T.pack (giTitle gi)))
  in filter matches (sortBy (comparing giName) groups)

maxGroupNotices :: Int
maxGroupNotices = 100

-- | Add a group notice (received via IM dialog 32).
guiAddGroupNotice :: GUIState -> BS.ByteString -> Text -> Text -> Text -> Text -> IO ()
guiAddGroupNotice gs = guiAddGroupNoticeAt gs Nothing

-- | 'guiAddGroupNotice' with the time it was written (Nothing = now).
guiAddGroupNoticeAt :: GUIState -> Maybe UTCTime -> BS.ByteString -> Text -> Text -> Text -> Text -> IO ()
guiAddGroupNoticeAt gs mWritten groupId groupName sender subject body = do
  now <- getCurrentTime
  let ts = maybe (liveTimeText now) (T.pack . storedTimeText) mWritten
      notice = GroupNotice
        { gnGroupId   = groupId
        , gnGroupName = groupName
        , gnSender    = sender
        , gnSubject   = subject
        , gnBody      = body
        , gnTime      = ts
        , gnNoticeId  = BS.empty
        }
  atomicModifyIORef' (gsGroupNotices gs) $ \s ->  -- B2b: atomic append (callback thread)
    let s' = s |> notice
    in (if Seq.length s' > maxGroupNotices then Seq.drop 1 s' else s', ())

-- | Store group members list for a group.
guiSetGroupMembers :: GUIState -> String -> [GroupMemberInfo] -> IO ()
guiSetGroupMembers gs groupId members = do
  modifyIORef' (gsGroupMembers gs) (Map.insert groupId members)
  writeIORef (gsGroupMembersLoading gs) Nothing

-- | Clear group members for a group.
guiClearGroupMembers :: GUIState -> String -> IO ()
guiClearGroupMembers gs groupId =
  modifyIORef' (gsGroupMembers gs) (Map.delete groupId)

-- | Store a group profile that came in. It opens no window ('guiOpenGroupInfo' does).
-- A profile the join question asked for answers the question (fee, open or closed) and stays there.
-- UDP thread; hs-render reads both refs.
guiSetGroupProfile :: GUIState -> GroupProfileData -> IO ()
guiSetGroupProfile gs gpd = do
  answered <- atomicModifyIORef' (gsGroupJoinAsk gs) $ \m -> case m of
    Just a | gjaGroupId a == gpdGroupId gpd, Nothing <- gjaTerms a ->
      let fee = gpdMemberFee gpd; open = gpdOpenEnroll gpd
      in fee `seq` open `seq` (Just a { gjaTerms = Just (fee, open) }, True)
    other -> (other, False)
  unless answered $ writeIORef (gsGroupProfile gs) (Just gpd)

-- | Grant was clicked on a script's "take L$" question: the second question, and what its yes will grant.
data DebitAsk = DebitAsk
  { daToast  :: !Word32         -- ^ tnId of the toast whose Grant was clicked
  , daTask   :: !BS.ByteString
  , daItem   :: !BS.ByteString
  , daMask   :: !Word32
  , daObject :: !Text
  , daOwner  :: !Text
  } deriving (Show)

-- | A button that costs L$, as it stands on the screen.
data PayShown = PayShown
  { psWhat :: !Text     -- ^ whom and how much: a button that pays something else is a new button
  , psSeen :: !Double   -- ^ seconds it has been on screen like that
  , psLast :: !Double   -- ^ monotonic seconds of its last drawing
  } deriving (Show)

-- | THE RULE for every button that costs L$ (Envy 2026-12-22): it counts only once it has been on screen for 0.7 s
-- with what it pays now. Until then it is drawn as 'ButtonWaiting'. One frame adds at most 0.25 s, so a freeze
-- between two drawings is not reading time, wherever in the frame it falls.
-- The renderer calls this in every frame with all paying ids its window can have, and with those it draws now and
-- what each pays ([] while the window is closed, which forgets them). Answer: does this id count? PIN_RENDER.
guiPayDrawn :: GUIState -> Double -> [Word32] -> [(Word32, Text)] -> IO (Word32 -> Bool)
guiPayDrawn gs now family drawn = do
  old <- readIORef (gsPayShown gs)
  let entry (i, what) = case Map.lookup i old of
        Just p | psWhat p == what -> (i, p { psSeen = psSeen p + min 0.25 (max 0 (now - psLast p)), psLast = now })
        _                         -> (i, PayShown what 0 now)
      new = Map.fromList (map entry drawn)
  unless (null drawn && not (any (`Map.member` old) family)) $
    writeIORef (gsPayShown gs) $! Map.union new (foldr Map.delete old family)
  pure (\i -> maybe False payCounts (Map.lookup i new))

-- | The click side of the rule: this id counts, and it was drawn with exactly what the click would pay now.
guiPayArmed :: GUIState -> Word32 -> Text -> IO Bool
guiPayArmed gs i what = maybe False (\p -> psWhat p == what && payCounts p) . Map.lookup i <$> readIORef (gsPayShown gs)

-- | Every id of the Pay window that can pay or ask: Pay, the yes, the quick amounts.
payButtonIds :: [Word32]
payButtonIds = 17000 : 17002 : [17010 .. 17014]

{-# INLINE payCounts #-}
payCounts :: PayShown -> Bool
payCounts p = psSeen p >= 0.7

-- | What a paying button pays: the Pay window's target and amount, a script's question, a group and its fee.
payWhat :: PayDialogData -> Int -> Text
payWhat pd amt = T.pack (uuidToString (pdTargetUUID pd) ++ (if pdIsAvatar pd then " person " else " object ") ++ show amt)

debitWhat :: DebitAsk -> Text
debitWhat a = T.pack (show (daToast a) ++ " " ++ show (daMask a))

joinWhat :: GroupJoinAsk -> Int -> Text
joinWhat a fee = T.pack (gjaGroupId a ++ " " ++ show fee)

-- | The second Remove click ends the friendship from 0.7 s to 5 s after the first.
{-# INLINE friendRemoveArmed #-}
friendRemoveArmed :: UTCTime -> UTCTime -> Bool
friendRemoveArmed now t = let d = diffUTCTime now t in d >= 0.7 && d <= 5

-- | The numbers of the link buttons: the last one given, and each link's own. A link keeps its number and no two links
-- share one. Given out by 'Viewer.GUI.Panels.numberLinks', looked up by 'Viewer.GUI.Panels.linkAt'; render thread only.
data LinkNumbers = LinkNumbers !Int !(Map.Map Text Int)

-- | The slots of these friends, new ones numbered after every slot ever given. Render thread only.
guiFriendSlots :: GUIState -> [String] -> IO (Map.Map String Int)
guiFriendSlots gs = slotsFor (gsFriendSlots gs)

-- | [IM-WHOSE] The slots of these conversations, by the same rule. Render thread only.
guiIMSlots :: GUIState -> [BS.ByteString] -> IO (Map.Map BS.ByteString Int)
guiIMSlots gs = slotsFor (gsIMSlots gs)

slotsFor :: Ord k => IORef (Map.Map k Int) -> [k] -> IO (Map.Map k Int)
slotsFor ref keys = do
  m0 <- readIORef ref
  let m1 = foldl' (\m k -> if Map.member k m then m else Map.insert k (Map.size m) m) m0 keys
  when (Map.size m1 /= Map.size m0) $ writeIORef ref m1
  pure m1

{-# INLINE imNumber #-}
-- | [IM-WHOSE] The number of a conversation's button: its slot, never its place. Whoever draws asks 'guiIMSlots' for all
-- conversations first, so each has one; the number of a slot not given yet stands for nobody.
imNumber :: Map.Map BS.ByteString Int -> BS.ByteString -> W.IMButton -> Word32
imNumber slots key = fromIntegral . W.imButton (Map.findWithDefault (Map.size slots) key slots)

-- | [IM-WHOSE] The conversation a slot belongs to, while it is still there.
guiIMAtSlot :: GUIState -> Int -> IO (Maybe (BS.ByteString, IMSession))
guiIMAtSlot gs slot = do
  slots <- readIORef (gsIMSlots gs)
  sessions <- readIORef (gsIMSessions gs)
  pure $ case [k | (k, s) <- Map.toList slots, s == slot] of
    (k:_) -> (,) k <$> Map.lookup k sessions
    []    -> Nothing

-- | The friend a slot belongs to, while that person is still a friend.
guiFriendAtSlot :: GUIState -> Int -> IO (Maybe (String, FriendInfo))
guiFriendAtSlot gs slot = do
  slots <- readIORef (gsFriendSlots gs)
  friends <- readIORef (gsFriends gs)
  pure $ case [u | (u, s) <- Map.toList slots, s == slot] of
    (u:_) -> (,) u <$> Map.lookup u friends
    []    -> Nothing

-- | A Join Group click. The join is sent only after the person has seen the fee and said yes: JoinGroupRequest
-- itself charges the fee, and the server asks nothing.
data GroupJoinAsk = GroupJoinAsk
  { gjaGroupId :: !String               -- ^ Group UUID string
  , gjaName    :: !Text                 -- ^ Name from the search row
  , gjaAskedAt :: !Double               -- ^ Monotonic seconds of the click (= of the profile request)
  , gjaTerms   :: !(Maybe (Int, Bool))  -- ^ (fee in L$, open enrolment) from the group's own profile reply
  } deriving (Show)

-- | What the question offers right now.
data GroupJoinChoice
  = JoinWaiting        -- ^ no reply yet: only Cancel
  | JoinNoAnswer       -- ^ no reply for 'groupJoinWaitS': Try again or Cancel. Never a join: nobody pays a fee the
                       --   window can't show (Envy 2026-12-21)
  | JoinClosed         -- ^ invitation only: only Close
  | JoinFor !Int       -- ^ open: the fee in L$
  deriving (Eq, Show)

groupJoinWaitS :: Double
groupJoinWaitS = 10

groupJoinChoice :: Double -> GroupJoinAsk -> GroupJoinChoice
groupJoinChoice now a = case gjaTerms a of
  Just (_, False)  -> JoinClosed
  Just (fee, True) -> JoinFor fee
  Nothing | now - gjaAskedAt a >= groupJoinWaitS -> JoinNoAnswer
          | otherwise -> JoinWaiting

-- | Open the join question for a group (a newer click replaces an older question). The caller requests the profile.
guiAskGroupJoin :: GUIState -> String -> Text -> IO ()
guiAskGroupJoin gs gid name = do
  now <- getMonotonicTime
  atomicModifyIORef' (gsGroupJoinAsk gs) (const (Just (GroupJoinAsk gid name now Nothing), ()))

-- | The Group Info window, by group id. Only a click on Info / View Info opens it; a profile that comes in does not.
data GroupInfoView
  = GroupInfoClosed
  | GroupInfoRaise !String   -- ^ asked for: one frame is drawn without the window, so that it appears anew, in front
  | GroupInfoOpen !String
  deriving (Eq, Show)

-- | Info / View Info was clicked. A window that is open already can lie behind the one with the button.
guiOpenGroupInfo :: GUIState -> String -> IO ()
guiOpenGroupInfo gs gid = writeIORef (gsGroupInfo gs) (GroupInfoRaise gid)

-- | Another group was selected in Search: an open window shows that one, a closed one stays closed.
guiGroupInfoFollows :: GUIState -> String -> IO ()
guiGroupInfoFollows gs gid = modifyIORef' (gsGroupInfo gs) $ \v -> case v of
  GroupInfoClosed  -> GroupInfoClosed
  GroupInfoRaise _ -> GroupInfoRaise gid
  GroupInfoOpen _  -> GroupInfoOpen gid

guiCloseGroupInfo :: GUIState -> IO ()
guiCloseGroupInfo gs = writeIORef (gsGroupInfo gs) GroupInfoClosed

-- | Store group roles for a group.
guiSetGroupRoles :: GUIState -> String -> [GroupRoleInfo] -> IO ()
guiSetGroupRoles gs groupId roles =
  modifyIORef' (gsGroupRoles gs) (Map.insert groupId roles)

-- | Store group titles for a group.
guiSetGroupTitles :: GUIState -> String -> [GroupTitleInfo] -> IO ()
guiSetGroupTitles gs groupId titles =
  modifyIORef' (gsGroupTitles gs) (Map.insert groupId titles)

-- | Add region info from MapBlockReply.
guiAddMapRegions :: GUIState -> [(Word16, Word16, String, Word8, Word32, Word8)] -> IO ()
guiAddMapRegions gs regions =
  modifyIORef' (wmsRegions (gsWorldMap gs)) $ \m ->
    foldl (\acc (gx, gy, name, access, flags, agents) ->
      Map.insert (gx, gy) (MapRegionInfo gx gy (T.pack name) access flags agents) acc
    ) m regions

-- | Add group search results from DirGroupsReply.
guiAddGroupSearchResults :: GUIState -> [(String, String, Int, Float)] -> IO ()
guiAddGroupSearchResults gs results = do
  let newResults = map (\(gid, name, members, order) ->
        GroupSearchResult
          { gsrGroupID     = T.pack gid
          , gsrName        = T.pack name
          , gsrMembers     = members
          , gsrSearchOrder = order
          }) results
  -- A search answers in several DirGroupsReply packets (live 09-28: 20+20+20+20+1 for "brewery"); each one used to
  -- REPLACE the list, so the panel showed only the last packet (1 group). Append, as People Search does; the
  -- search handlers clear the list when a new query starts. Atomic: this runs on the UDP callback thread.
  atomicModifyIORef' (gssResults (gsGroupSearchSt gs)) (\existing -> (existing <> Seq.fromList newResults, ()))
  writeIORef (gssSearching (gsGroupSearchSt gs)) False

-- | Mark an inventory row as a pending worn observation. The reducer resolves
-- item links to their canonical base UUID before the atomic update.
{-# INLINE guiMarkWorn #-}
guiMarkWorn :: InventoryState -> String -> IO ()
guiMarkWorn inv itemId = do
  nodes <- readIORef (invNodes inv)
  index <- inventoryIndexOf inv nodes
  case lookupInventoryItem index itemId of
    Just entry -> atomicModifyIORef' (invWornState inv) $ \state ->
      (markWornPending index entry state, ())
    Nothing -> pure ()

-- | Remove the canonical base identified by an item, target, or known source
-- link UUID. Raw inventory records are never removed here.
{-# INLINE guiMarkUnworn #-}
guiMarkUnworn :: InventoryState -> String -> IO ()
guiMarkUnworn inv itemId = do
  nodes <- readIORef (invNodes inv)
  index <- inventoryIndexOf inv nodes
  atomicModifyIORef' (invWornState inv) $ \state ->
    (removeWornEntry index itemId state, ())

-- | Atomically replace/reconcile canonical worn state from one complete COF
-- snapshot. The returned pair is @(old canonical count, new canonical count)@.
-- A total atomic swap makes concurrent pending updates linearizable: they land
-- wholly before or wholly after the authoritative snapshot, never half-applied.
{-# INLINE guiApplyCofSnapshot #-}
guiApplyCofSnapshot :: InventoryState -> [InvEntry] -> IO (Int, Int)
guiApplyCofSnapshot inv snapshotEntries = do
  nodes <- readIORef (invNodes inv)
  let index = buildInventoryIndex (Map.insert "__cof_snapshot__" snapshotEntries nodes)
      replacement = reconcileCofSnapshot index snapshotEntries
  atomicModifyIORef' (invWornState inv) $ \old ->
    (replacement, (wornStateSize old, wornStateSize replacement))

-- | Rebuild the exact UI action table for the command frame about to be
-- submitted. PIN class: PIN_RENDER. It runs only inside 'renderAllPanels' on
-- @hs-render@; no ownership or forcing lane moves.
-- [INV46] The table is the stable one of 'refreshInvDerived' (every item / folder keeps one action ID
-- for the session); OPENGIRL_INV_INCR=0 = the positional per-map build below, unchanged.
{-# INLINE refreshInventoryActionFrame #-}
refreshInventoryActionFrame :: GUIState -> InventoryState -> IO ()
refreshInventoryActionFrame gs inv
  | invIncr inv = do
      (d, stepped) <- refreshInvDerived inv
      case d of
        InvDerived{ dTable = table } -> writeIORef (invActionFrame inv) table
      -- Today's warning set: recomputed after a step, or when the panels closed (the set was emptied)
      -- and a duplicate is still present; only lines not in the previous set are logged.
      previous <- readIORef (invActionRejects inv)
      when (stepped || Set.null previous) $ do
        let current = derivedWarnings d
        when (not (Set.null current && Set.null previous)) $ do
          newRejects <- atomicModifyIORef' (invActionRejects inv) $ \prev ->
            (current, Set.toAscList (current `Set.difference` prev))
          mapM_ (guiLogWarn gs) newRejects
      invDerivedLiveLine inv
  | otherwise = do
      nodes <- readIORef (invNodes inv)
      recent <- readIORef (invRecentItems inv)
      memo <- readIORef (invActionMemo inv)
      case memo of
        -- [INVPRE] Same tree + recent list as the frame that built the table: reuse it. With the whole
        -- inventory preloaded, rebuilding it was O(entire inventory) on every open-panel frame.
        Just (n0, r0, frame0) | samePtr n0 nodes && samePtr r0 recent ->
          writeIORef (invActionFrame inv) frame0
        _ -> rebuildInventoryActionFrame gs inv nodes recent

-- | [INV46] OPENGIRL_INV_INCR: default ON; @0@ = today's whole-map paths (invViewMemo / invActionMemo /
-- the positional 'buildInventoryActionFrame'), unchanged. Read once per process.
{-# NOINLINE invIncrOn #-}
invIncrOn :: Bool
invIncrOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_INV_INCR")

-- | [INV46] The Inventory panel's derived state for the current raw map + recent list
-- ('Viewer.InventoryDerived'): the stored one when both are the same objects, else one
-- 'stepDerivedWith' from it (the first map of the session: 'fullDerived'). Forced and stored, and the
-- shared index memo ('inventoryIndexOf') is seeded with its index, so Worn / Recent / the handlers get
-- the incremental index too. Returns whether it stepped.
-- PIN class: PIN_RENDER. Called only from 'refreshInventoryActionFrame' and 'renderInventory' inside
-- 'renderAllPanels' on hs-render; the first call of a frame does the work, the second hits. The map
-- and the recent list are bound STRICTLY before the pointer compares (12-06 samePtr rule).
{-# INLINE refreshInvDerived #-}
refreshInvDerived :: InventoryState -> IO (InvDerived, Bool)
refreshInvDerived = refreshInvDerivedWith NegNone

-- | 'refreshInvDerived' with a NEG variant (inv-filter-bench only).
{-# INLINE refreshInvDerivedWith #-}
refreshInvDerivedWith :: DerivedNeg -> InventoryState -> IO (InvDerived, Bool)
refreshInvDerivedWith neg inv = do
  nodes <- evaluate =<< readIORef (invNodes inv)
  recent <- evaluate =<< readIORef (invRecentItems inv)
  memo <- readIORef (invDerived inv)
  case memo of
    Just d@InvDerived{ dNodes = n0, dRecent = r0 } | samePtr n0 nodes && samePtr r0 recent -> pure (d, False)
    _ -> do
      t0 <- getMonotonicTime
      (d1, keys, rawChanged) <- case memo of
        Nothing -> pure (fullDerived nodes recent, Nothing, True)
        Just d0@InvDerived{ dNodes = n0 } -> do
          let (d', k) = stepDerivedWith neg d0 nodes recent
          pure (d', k, not (samePtr n0 nodes))
      d1' <- evaluate d1
      t1 <- getMonotonicTime
      writeIORef (invDerived inv) (Just d1')
      case d1' of
        InvDerived{ dIndex = ix } -> atomicWriteIORefForced (invIndexMemo inv) (Just (nodes, ix))
      let ms = (t1 - t0) * 1000
          buckets = Map.size nodes
      modifyIORef' (invDerivedStats inv) $ \s -> s
        { idsSteps = idsSteps s + 1
        , idsIncr = idsIncr s + maybe 0 (const 1) keys
        , idsFull = idsFull s + maybe 1 (const 0) keys
        , idsMaxMs = max (idsMaxMs s) ms
        , idsKeys = case keys of
            Just k | rawChanged -> Map.insertWith (+) k 1 (idsKeys s)
            _ -> idsKeys s
        , idsBigIncr = idsBigIncr s + (case keys of
            Just k | rawChanged && k <= 32 && buckets >= 1000 -> 1
            _ -> 0)
        }
      pure (d1', True)

-- | [INV46] Step counters for the live line. 'idsKeys' = changed raw keys per incremental step on a
-- NEW raw map (a recent-list-only step diffs nothing and is not counted there) -> steps.
data InvDerivedStats = InvDerivedStats
  { idsSteps    :: !Int
  , idsIncr     :: !Int
  , idsFull     :: !Int
  , idsMaxMs    :: !Double
  , idsKeys     :: !(Map.Map Int Int)
  , idsBigIncr  :: !Int     -- ^ incremental steps on a new raw map of >= 1,000 buckets with <= 32 changed keys
  , idsLogged   :: !Int     -- ^ idsSteps when the line was last printed
  , idsLastLog  :: !Double  -- ^ monotonic seconds of the last line
  }

emptyInvDerivedStats :: InvDerivedStats
emptyInvDerivedStats = InvDerivedStats 0 0 0 0 Map.empty 0 0 (-1.0e9)

-- | [INV46] The live line, at most once per 10 s and only when the step count changed:
-- @[INV46] derived: steps=<s> incr=<i> full=<f> maxms=<m> keysmed=<k> bigincr=<b>@.
-- keysmed = the median of 'idsKeys' (-1 = no incremental step on a new map yet). PIN_RENDER.
{-# INLINE invDerivedLiveLine #-}
invDerivedLiveLine :: InventoryState -> IO ()
invDerivedLiveLine inv = do
  s <- readIORef (invDerivedStats inv)
  when (idsSteps s /= idsLogged s) $ do
    now <- getMonotonicTime
    when (now - idsLastLog s >= 10) $ do
      let hist = Map.toAscList (idsKeys s)
          total = sum (map snd hist)
          median = go ((total + 1) `div` 2) hist
          go _ [] = -1
          go need ((k, c) : rest) = if c >= need then k else go (need - c) rest
      putStrLn ("[INV46] derived: steps=" ++ show (idsSteps s) ++ " incr=" ++ show (idsIncr s)
                ++ " full=" ++ show (idsFull s) ++ " maxms=" ++ showFFloat (Just 2) (idsMaxMs s) ""
                ++ " keysmed=" ++ show (if total == 0 then -1 else median)
                ++ " bigincr=" ++ show (idsBigIncr s))
      hFlush stdout
      writeIORef (invDerivedStats inv) s { idsLogged = idsSteps s, idsLastLog = now }

-- | [INVPRE] Same heap object: the memo-key test for a value read back from an IORef.
{-# INLINE samePtr #-}
samePtr :: a -> a -> Bool
samePtr a b = isTrue# (reallyUnsafePtrEquality# a b)

-- | [INV46] The inventory index of @nodes@ (the map the caller just read from 'invNodes'), built
-- ONCE per map and shared by every reader: the Inventory / Worn / Recent panels, the wear calls and
-- the inventory handlers. It was rebuilt whole by each of them, on every 5th-frame panel rebuild
-- while Worn or Recent was open. Keyed by the map object ('samePtr'): every publish stores a new
-- map, so a stale index is never returned, and a missed pointer test only costs a rebuild. The value
-- IS @buildInventoryIndex nodes@. Not for 'guiApplyCofSnapshot': it indexes an extra bucket.
-- PIN class: FREE. Any thread may call it: a caller that misses forces its OWN fresh build
-- ('evaluate': both strict Data.Map.Strict fields, spine and values) before it stores it, so the
-- memo only ever holds an evaluated index and no thunk is forced by two threads. Two callers that
-- miss together each build their own; the later store wins, and both are correct.
-- The key is bound STRICTLY before the compare (12-06 samePtr rule: samePtr does not force), so the
-- stored key and every later compare see the evaluated map, even if invNodes ever held a thunk.
{-# INLINE inventoryIndexOf #-}
inventoryIndexOf :: InventoryState -> Map.Map String [InvEntry] -> IO InventoryIndex
inventoryIndexOf inv nodes0 = do
  nodes <- evaluate nodes0
  memo <- readIORef (invIndexMemo inv)
  case memo of
    Just (k, ix) | samePtr k nodes -> pure ix
    _ -> do
      ix <- evaluate (buildInventoryIndex nodes)
      atomicWriteIORefForced (invIndexMemo inv) (Just (nodes, ix))
      pure ix

rebuildInventoryActionFrame :: GUIState -> InventoryState -> Map.Map String [InvEntry] -> Seq InvEntry -> IO ()
rebuildInventoryActionFrame gs inv nodes recent = do
  let rawEntries = concatMap id (Map.elems nodes)
      rawTargets = Set.fromList (map entryTarget rawEntries)
      recentOnly =
        [ entry
        | entry <- toList recent
        , Set.notMember (entryTarget entry) rawTargets
        ]
      (frame, registrationErrors) =
        buildInventoryActionFrame (rawEntries ++ recentOnly)
      currentRejects = Set.fromList (map formatRegistrationError registrationErrors)
  writeIORef (invActionFrame inv) frame
  writeIORef (invActionMemo inv) (Just (nodes, recent, frame))
  newRejects <- atomicModifyIORef' (invActionRejects inv) $ \previous ->
    (currentRejects, Set.toAscList (currentRejects `Set.difference` previous))
  mapM_ (guiLogWarn gs) newRejects
  where
    entryTarget InvEntryItem{ieItemId = iid} = InventoryItemAction iid
    entryTarget InvEntryFolder{ieFolderId = fid} = InventoryFolderAction fid
    formatRegistrationError err =
      "[InventoryIdentity] rejected duplicate action registration: " ++ show err

-- | Maximum number of recent items to track.
maxRecentItems :: Int
maxRecentItems = 50

-- | Add an item to the recent items list (newest at front).
guiAddRecentItem :: InventoryState -> InvEntry -> IO ()
guiAddRecentItem inv entry = case entry of
  InvEntryItem { ieItemId = iid } -> modifyIORef' (invRecentItems inv) $ \s ->
    -- INV-10: drop any prior occurrence of this item before prepending so
    -- repeated clicks move it to the front instead of piling up duplicates.
    let deduped = Seq.filter (\e -> case e of InvEntryItem { ieItemId = i } -> i /= iid; _ -> True) s
        s' = entry Seq.<| deduped
    in if Seq.length s' > maxRecentItems then Seq.take maxRecentItems s' else s'
  _ -> pure ()  -- Don't track folders

-- | Save friend notes to file. [NOTES-FAVS] In UTF-8: in the console's code page one letter it lacks (a curly quote, a
-- heart) stopped the whole file, that save and every later one, and nobody was told. The answer says how it ended.
saveFriendNotes :: Map.Map String Text -> FilePath -> IO (IO SFW.Saved)
saveFriendNotes notes path = SFW.swSaveLinesTold path SFW.EncUtf8 SFW.NoMkDir $ \putL ->
  mapM_ (\(k, v) -> putL $ k ++ "|" ++ T.unpack v) (Map.toList notes)

-- | Load friend notes from file, 0.7.3's too (in the PC's code page).
loadFriendNotes :: FilePath -> IO (Map.Map String Text)
loadFriendNotes path = do
  ls <- map T.unpack <$> SFW.swReadOwnLines path
  let entries = [ (k, T.pack v) | line <- ls
                , let (k, rest) = break (== '|') line
                , '|':v <- [rest]
                , not (null k) ]
  return $! Map.fromList entries

-- | Set a friend note.
guiSetFriendNote :: GUIState -> String -> Text -> IO ()
guiSetFriendNote gs uuidStr note = do
  if T.null note
    then modifyIORef' (gsFriendNotes gs) $ Map.delete uuidStr
    else modifyIORef' (gsFriendNotes gs) $ Map.insert uuidStr note
  notes <- readIORef (gsFriendNotes gs)
  saved <- saveFriendNotes notes "friend_notes.txt"
  guiTellSaved gs "Note not saved" Nothing [("friend_notes.txt", saved)]

-- | Get a friend note.
guiGetFriendNote :: GUIState -> String -> IO Text
guiGetFriendNote gs uuidStr = do
  notes <- readIORef (gsFriendNotes gs)
  return $ Map.findWithDefault T.empty uuidStr notes

-- | The local outfits.txt as read at startup (the one-time import's source).
guiGetOutfits :: GUIState -> IO [SavedOutfit]
guiGetOutfits gs = readIORef (gsOutfits gs)

-- findMyOutfitsFolder: in Viewer.InventoryModel (pure, so the OFQC selftest
-- links it without the renderer FFI); re-exported from here.

-- | The account's outfits as our tree holds them: the type-47 folders directly
-- under My Outfits, by name (case-folded), then id. The Outfits panel, the
-- outfit commands and every outfit button read this one list. The link count
-- (item links, asset type 24) is known once the folder has been read.
serverOutfitRows :: Map.Map String [InvEntry] -> Set.Set String -> [ServerOutfit]
serverOutfitRows nodes fetched = case findMyOutfitsFolder nodes of
  Nothing -> []
  Just myo -> sortOn (\o -> (T.toCaseFold (srvName o), srvFolderId o))
    [ ServerOutfit fid (T.pack nm) (links fid)
    | InvEntryFolder nm fid t <- Map.findWithDefault [] myo nodes, t == 47 ]
  where
    links fid
      | Set.member fid fetched =
          Just (length [ () | InvEntryItem{ieAssetType = 24} <- Map.findWithDefault [] fid nodes ])
      | otherwise = Nothing

-- | The once-per-account outfits.txt import's record: one "agentId TAB outfit
-- name" line per outfit already copied to that account's My Outfits.
-- OpenGirl-only UI state (the outfits themselves live on the server). A
-- relative path beside outfits.txt; every read and write is in catch.
outfitsImportedFile :: FilePath
outfitsImportedFile = "outfits_imported.txt"

-- | The outfit names already imported for one agent. Unreadable = none.
loadImportedOutfits :: String -> IO (Set.Set String)
loadImportedOutfits agentId =
  catch (do ex <- doesFileExist outfitsImportedFile
            if not ex then pure Set.empty else do
              content <- withFile outfitsImportedFile ReadMode $ \h -> hSetEncoding h utf8 >> hGetContents' h
              pure (Set.fromList [ name | l <- lines content
                                        , (a, '\t' : name) <- [break (== '\t') (filter (/= '\r') l)]
                                        , a == agentId, not (null name) ]))
        (\(_ :: SomeException) -> pure Set.empty)

-- | Append one imported outfit (written before it returns, so the line is on
-- disk before the next outfit is created). False = the write failed.
-- Synchronous on purpose (not 'SFW.swAppend', which queues and may drop), but
-- through "Viewer.SafeFile": no GHC Handle close, so a held volume holds only
-- the import worker, never a GC sync. Same bytes as the old UTF-8 hPutStrLn.
appendImportedOutfit :: String -> String -> IO Bool
appendImportedOutfit agentId name =
  catch (SafeFile.appendText "appendImportedOutfit" (Just utf8) outfitsImportedFile
           (T.pack (agentId ++ "\t" ++ map flat name ++ "\n")) >> pure True)
        (\(_ :: SomeException) -> pure False)
  where flat c = if c == '\t' || c == '\n' || c == '\r' then ' ' else c

-- | Load outfits from file.
loadOutfits :: FilePath -> IO [SavedOutfit]
loadOutfits fp = do
  exists <- doesFileExist fp
  if not exists then return []
  else catch
    (do content <- readFile fp
        let ls = filter (not . null) (lines content)
        return $ map parseLine ls)
    (\(_ :: SomeException) -> return [])
  where
    parseLine l = case break (== '\t') l of
      (name, '\t':rest) ->
        -- INV-5: split items on tab (not whitespace) so spaces in item names survive.
        let items = map parseItem (filter (not . null) (splitOnTab rest))
        in SavedOutfit (T.pack name) items
      _ -> SavedOutfit (T.pack l) []
    splitOnTab str = case break (== '\t') str of
      (field, '\t':rest) -> field : splitOnTab rest
      (field, _)         -> [field]
    parseItem s = case splitOn3 '|' s of
      (iid, name, atStr) -> (iid, name, maybe 0 id (readMaybe atStr))
    splitOn3 c str =
      let (a, rest1) = break (== c) str
          (b, rest2) = break (== c) (drop 1 rest1)
          c' = drop 1 rest2
      in (a, b, c')

-- | Persisted UI color theme (ui_theme.txt): 0=CaliGirl, 1=CottageGirl, 2=GothGirl.
-- Default 2 (GothGirl) when the file is absent or unreadable. (yeuph 2026-07-03)
uiThemeFile :: FilePath
uiThemeFile = "ui_theme.txt"

-- [SMALLFILE-WRITER] 2026-11-05: the ui_theme / ui_frost / ui_scale / window_mode saves are queued to the writer
-- thread (the frost slider saves on every change, i.e. possibly every frame of a drag: one pending write, the newest
-- value wins). Their loaders read through a queued save (PreSession reads theme + scale; Envy READ (b)).
loadUiTheme :: IO Int
loadUiTheme =
  (do ms <- SFW.swReadString uiThemeFile
      case ms of
        Nothing -> pure 2
        Just s ->
          case reads s of
            [(n, _)] | n >= 0 && n <= 2 -> pure (n :: Int)
            _                           -> pure 2)
    `catch` \(_ :: SomeException) -> pure 2

saveUiTheme :: Int -> IO ()
saveUiTheme n = SFW.swReplace uiThemeFile SFW.EncLocale SFW.NoMkDir (T.pack (show n))

-- | Persisted UI/text scale (#10, ui_scale.txt): user multiplier on the 1.5
-- baseline, one of {0.5,0.75,1,1.5,2}. Migrate the former 3x option to 2x;
-- default 1.5 on a primary monitor at least 3840 pixels wide, otherwise 1.0,
-- when absent, unreadable, or unsupported. Mirrors ui_theme.txt (not the
-- main config) so it applies at renderer-ready alongside the theme.
-- FG1 follows the per-run UI preference files used by theme and scale.
-- Owner 12-05 (alpha 5): integer percent 0..20, default 10 when the file is absent or unreadable; a saved
-- value wins. Rounds half away from zero (floor (x + 0.5) on the clamped, non-negative value) to match the
-- engine's UiFrost::clampPercent, so an old fractional file loads to the same integer on both sides.
{-# INLINE clampUiFrost #-}
clampUiFrost :: Float -> Float
clampUiFrost x | isNaN x || isInfinite x = 0
               | otherwise = fromIntegral (floor (max 0 (min 20 x) + 0.5) :: Int)

{-# INLINE defaultUiFrost #-}
defaultUiFrost :: Float
defaultUiFrost = 10

loadUiFrost :: IO Float
loadUiFrost =
  (do s <- maybe "" id <$> SFW.swReadString "ui_frost.txt"
      pure $ case reads s of
        [(x, rest)] | all (== ' ') rest || null (words rest) -> clampUiFrost x
        _ -> defaultUiFrost)
    `catch` \(_ :: SomeException) -> pure defaultUiFrost

saveUiFrost :: Float -> IO ()
saveUiFrost x = SFW.swReplace "ui_frost.txt" SFW.EncLocale SFW.NoMkDir
  (T.pack (show (truncate (clampUiFrost x) :: Int)))

uiScaleFile :: FilePath
uiScaleFile = "ui_scale.txt"

loadUiScale :: IO Float
loadUiScale = do
  -- Startup enables DPI awareness before loading GUI settings, so this is the
  -- physical primary-monitor width even when Windows display scaling is enabled.
  defaultScale <- (do (width, _) <- getScreenSize
                      pure $ if width >= 3840 then 1.5 else 1.0)
    `catch` \(_ :: SomeException) -> pure 1.0
  (do ms <- SFW.swReadString uiScaleFile   -- read through a queued save; closed before migrating the saved value
      case ms of
        Nothing -> pure defaultScale
        Just s ->
          case reads s of
            [(x, _)] | x == 3.0 -> saveUiScale 2.0 >> pure 2.0
                     | x `elem` [0.5, 0.75, 1.0, 1.5, 2.0] -> pure (x :: Float)
            _ -> pure defaultScale)
    `catch` \(_ :: SomeException) -> pure defaultScale

-- | Nothing preserves the existing startup policy (including the legacy
-- OPENGIRL_BORDERLESS opt-out). An explicit saved choice wins at renderer-ready.
loadWindowedMode :: IO (Maybe Bool)
loadWindowedMode =
  (do s <- maybe "" id <$> SFW.swReadString "window_mode.txt"
      pure $ case words s of
        ["Windowed"] -> Just True
        ["Fullscreen"] -> Just False
        _ -> Nothing)
    `catch` \(_ :: SomeException) -> pure Nothing

saveWindowedMode :: Bool -> IO ()
saveWindowedMode windowed =
  SFW.swReplace "window_mode.txt" SFW.EncLocale SFW.NoMkDir
    (T.pack (if windowed then "Windowed\n" else "Fullscreen\n"))

-- | WINDOW RECT (backlog d, Envy 12-08): @window_rect.txt@ holds the world window's last NORMAL outer
-- rect in screen px and whether it was maximized, one line "x y w h max". A separate file, so
-- window_mode.txt parsing stays as it was in old and new builds.
data SavedWindowRect = SavedWindowRect
  { swrX :: !Int32, swrY :: !Int32, swrW :: !Int32, swrH :: !Int32, swrMaximized :: !Bool }
  deriving (Eq, Show)

data LaunchRectSource
  = LaunchSaved | LaunchFallbackNoFile | LaunchFallbackBadFile | LaunchFallbackOffMonitor
  deriving (Eq, Show)

-- | The windowed-load window: OUTER (x, y, w, h), maximized, and why.
data LaunchRect = LaunchRect
  { lrRect :: !(Int32, Int32, Int32, Int32), lrMaximized :: !Bool, lrSource :: !LaunchRectSource }
  deriving (Eq, Show)

windowRectFile :: FilePath
windowRectFile = "window_rect.txt"

-- | Exactly five fields: x y (|v| <= 100000), w >= 320, h >= 240 (both <= 100000), max 0 or 1.
-- Anything else is a bad file (the launch falls back to today's 80 % rule).
parseWindowRect :: String -> Maybe SavedWindowRect
parseWindowRect s = case words s of
  [xs, ys, ws, hs, ms]
    | Just x <- coord xs, Just y <- coord ys, Just w <- coord ws, Just h <- coord hs
    , w >= 320, h >= 240
    , Just m <- flag ms
    -> Just (SavedWindowRect x y w h m)
  _ -> Nothing
  where
    coord t = case readMaybe t :: Maybe Integer of
      Just v | abs v <= 100000 -> Just (fromInteger v)
      _                        -> Nothing
    flag "0" = Just False
    flag "1" = Just True
    flag _   = Nothing

renderWindowRect :: SavedWindowRect -> String
renderWindowRect r =
  unwords [show (swrX r), show (swrY r), show (swrW r), show (swrH r), if swrMaximized r then "1" else "0"]
    ++ "\n"

-- | CAPTION RULE (Envy r2): the rect's top 30 px strip lies inside the work area (left, top, width,
-- height) for its full height and overlaps it by >= 100 px of width, so the user can grab it.
captionOnWorkArea :: (Int32, Int32, Int32, Int32) -> SavedWindowRect -> Bool
captionOnWorkArea (wl, wt, ww, wh) r =
  let captionPx = 30
      minOverlapPx = 100
      overlap = min (wl + ww) (swrX r + swrW r) - max wl (swrX r)
  in swrY r >= wt && swrY r + captionPx <= wt + wh && overlap >= minOverlapPx

-- | The windowed-load launch rect. Pure (m31 WINDOW_RECT_GATE). @works@ = every monitor's work area,
-- @primary@ = the primary work area, @file@ = window_rect.txt's contents (Nothing = no file).
-- Restore the saved rect + maximized exactly when its caption passes 'captionOnWorkArea' on SOME
-- work area (no clamping: a window across monitors or wider than one comes back as it was); else
-- today's 80 % rule ('workFractionRect' of the primary work area, the function
-- createWindowWorkFraction uses), never maximized.
chooseLaunchRect :: [(Int32, Int32, Int32, Int32)] -> (Int32, Int32, Int32, Int32) -> Maybe String -> LaunchRect
chooseLaunchRect works primary file = case file of
  Nothing -> fallback LaunchFallbackNoFile
  Just s -> case parseWindowRect s of
    Nothing -> fallback LaunchFallbackBadFile
    Just r
      | any (`captionOnWorkArea` r) works ->
          LaunchRect (swrX r, swrY r, swrW r, swrH r) (swrMaximized r) LaunchSaved
      | otherwise -> fallback LaunchFallbackOffMonitor
  where
    fallback = LaunchRect (workFractionRect primary) False

launchRectSourceName :: LaunchRectSource -> String
launchRectSourceName src = case src of
  LaunchSaved              -> "saved"
  LaunchFallbackNoFile     -> "fallback-nofile"
  LaunchFallbackBadFile    -> "fallback-badfile"
  LaunchFallbackOffMonitor -> "fallback-offmonitor"

-- | window_rect.txt's contents, read through a queued save; Nothing = no file (or unreadable).
loadWindowRect :: IO (Maybe String)
loadWindowRect = SFW.swReadString windowRectFile `catch` \(_ :: SomeException) -> pure Nothing

-- | Save the world window's windowed rect (backlog d). Called on logout, on the TP-restart fast path
-- and before the Graphics switch to fullscreen. A fullscreen or gone window writes nothing, so the
-- file keeps the last windowed rect. PIN_RENDER (the HWND owner).
saveWorldWindowRect :: String -> HWND -> IO ()
saveWorldWindowRect at hwnd = do
  captured <- captureWindowedRect hwnd `catch` \(_ :: SomeException) -> pure Nothing
  case captured of
    Nothing -> putStrLn ("[WINDOW-RECT] save skipped (not windowed) at=" ++ at)
    Just (x, y, w, h, maxed) -> do
      let r = SavedWindowRect x y w h maxed
      SFW.swReplace windowRectFile SFW.EncLocale SFW.NoMkDir (T.pack (renderWindowRect r))
      putStrLn ("[WINDOW-RECT] saved rect=" ++ show x ++ "," ++ show y ++ "," ++ show w ++ "x" ++ show h
                ++ " max=" ++ (if maxed then "1" else "0") ++ " at=" ++ at)
  hFlush stdout

saveUiScale :: Float -> IO ()
saveUiScale x = SFW.swReplace uiScaleFile SFW.EncLocale SFW.NoMkDir (T.pack (show x))

-- | [SMALLFILE-WRITER] 2026-11-05 (FRZ C commit 2): a whole-file save, built in memory the way the old
-- @withFile path WriteMode@ body wrote it (each line put on the handle became one @putL@) and handed to the writer
-- thread as ONE replace, in the same encoding ('SFW.swSaveLines'). The caller never touches the disk; a newer save
-- of the same path supersedes a queued one; a failed write is printed + counted by the writer.
saveLines :: FilePath -> SFW.Enc -> SFW.MkDir -> ((String -> IO ()) -> IO a) -> IO ()
saveLines = SFW.swSaveLines

-- | [EXPORT-TRUE] Say how saves ended once the disk has answered ('SFW.swSaveLinesTold'), never before: @okLine n@
-- in the console for the n files that are really there (Nothing = say nothing: a note, a favorite); every other one by
-- name with the reason in the console, and ONE toast titled @failTitle@, all with the folder (the names are relative).
-- Returns at once: the wait is a thread of its own, so a held disk holds neither hs-render nor the writer. PIN class
-- FREE: names and reasons arrive forced, the rest it reads is plain data.
guiTellSaved :: GUIState -> Text -> Maybe (Int -> String) -> [(FilePath, IO SFW.Saved)] -> IO ()
guiTellSaved gs failTitle okLine saves = getCurrentDirectory >>= \dir -> void $ forkIO $ do
  ends <- mapM snd saves
  let ok = length (filter (== SFW.SavedOk) ends)
      bad = [ (f, why) | ((f, _), SFW.SavedNot why) <- zip saves ends ]
      more = if length bad > 1 then " and " ++ show (length bad - 1) ++ " more" else ""
  case okLine of
    Just line | ok > 0 -> guiLogInfo gs (line ok ++ " in " ++ dir)
    _                  -> pure ()
  mapM_ (\(f, why) -> guiLogError gs ("Could not save " ++ f ++ " in " ++ dir ++ ": " ++ why)) bad
  case bad of
    (f, why) : _ -> void $ guiAddToast gs failTitle
      (T.pack (f ++ more ++ " could not be written: " ++ why ++ ". Folder: " ++ dir)) [] BS.empty 12.0
    [] -> pure ()

-- | 'withFile' for the chat / IM history and log files, in UTF-8. The default was the console code page (CP437 on
-- BoxName), which cannot encode an emoji: hPutStrLn threw on the first one, so saveIMHistory left im_history.txt
-- cut off at that line (every later session lost; the catch swallowed it), the dated logs dropped the line, and
-- UTF-8 read back as mojibake ("caf\x00e9" as two junk glyphs). ROUNDTRIP: a byte an older build wrote in the code
-- page reads back as an escape and is written back unchanged, instead of failing the whole file.
-- (2026-09-30, lane D, with the chat-emoji fix.)
withUtf8File :: FilePath -> IOMode -> (Handle -> IO a) -> IO a
withUtf8File fp mode act = withFile fp mode $ \h -> do
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= hSetEncoding h
  act h

-- | Save chat history to file. Format: from\tmessage\tchatType\ttime
saveChatHistory :: Seq ChatMessage -> FilePath -> IO ()
saveChatHistory msgs fp = void (saveChatHistoryTold msgs fp)

saveChatHistoryTold :: Seq ChatMessage -> FilePath -> IO (IO SFW.Saved)
saveChatHistoryTold msgs fp =
  catch (SFW.swSaveLinesTold fp SFW.EncUtf8 SFW.NoMkDir $ \putL ->
    mapM_ (\cm -> putL $
      T.unpack (cmFrom cm) ++ "\t" ++
      T.unpack (cmMessage cm) ++ "\t" ++
      show (cmChatType cm) ++ "\t" ++
      T.unpack (timeToFile (cmTime cm))
    ) (toList msgs)
  ) (\(e :: SomeException) -> return (return (SFW.SavedNot (show e))))

-- | Both histories, at logout ('saveChatHistory', 'saveIMHistory'). Returns how it ended: 'SFW.SavedOk' = both are on
-- the disk.
saveHistoriesTold :: Seq ChatMessage -> FilePath -> Map.Map BS.ByteString IMSession -> FilePath -> IO (IO SFW.Saved)
saveHistoriesTold msgs chatFile sessions imFile = do
  chat <- saveChatHistoryTold msgs chatFile
  im <- saveIMHistoryTold sessions imFile
  pure (chat >>= \r -> if r == SFW.SavedOk then im else pure r)

-- | Load chat history from file.
loadChatHistory :: FilePath -> IO (Seq ChatMessage)
loadChatHistory fp = do
  exists <- doesFileExist fp
  if not exists then return Seq.empty
  else catch
    (do content <- withUtf8File fp ReadMode hGetContents'
        let ls = filter (not . null) (lines content)
            msgs = map parseLine ls
        return $ Seq.fromList msgs)
    (\(_ :: SomeException) -> return Seq.empty)
  where
    -- Replayed history carries no source UUID: the on-disk format never stored
    -- one, and a resident who spoke in a past session is not addressable now.
    -- Those rows fall back to the name match, exactly as they did before.
    parseLine l = case break (== '\t') l of
      (from, '\t':rest1) -> case break (== '\t') rest1 of
        (msg, '\t':rest2) -> case break (== '\t') rest2 of
          (ct, '\t':time) -> ChatMessage (T.pack from) (T.pack msg)
                               (maybe 0 id (readMaybe ct)) (timeFromFile (T.pack time)) ""
          _ -> ChatMessage (T.pack from) (T.pack msg) 0 "" ""
        _ -> ChatMessage (T.pack from) (T.pack rest1) 0 "" ""
      _ -> ChatMessage "" (T.pack l) 0 "" ""

-- | First line of an IM history file whose MSG from/text fields are escaped ('escapeIMField').
-- A file without it (saved before 2026-11-11) loads raw, exactly as before; older builds skip the
-- line (it is not a SESSION line).
imHistoryEscapedMarker :: String
imHistoryEscapedMarker = "IMHIST\t2"

-- | One MSG field on one line: a message with a line break used to end its MSG line early, the
-- loader dropped the rest of that conversation, and the next quit saved it without them (alpha
-- triage A7a, 2026-11-11). Backslash, line feed, carriage return and tab become \\ \n \r \t.
escapeIMField :: String -> String
escapeIMField = concatMap esc
  where
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c    = [c]

-- | Inverse of 'escapeIMField'. A backslash before any other character stays as it is.
unescapeIMField :: String -> String
unescapeIMField ('\\':c:rest) = case c of
  'n'  -> '\n' : unescapeIMField rest
  'r'  -> '\r' : unescapeIMField rest
  't'  -> '\t' : unescapeIMField rest
  '\\' -> '\\' : unescapeIMField rest
  _    -> '\\' : unescapeIMField (c : rest)
unescapeIMField (c:rest) = c : unescapeIMField rest
unescapeIMField [] = []

-- | Save IM history to file. Format: the 'imHistoryEscapedMarker' line, then one session per block,
-- separated by blank lines.
-- Session header: SESSION\tpartnerUUIDhex\tpartnerName\tisGroup\tisMuted
-- Message lines: MSG\tfrom\ttext\ttime\tisMe (from and text escaped)
saveIMHistory :: Map.Map BS.ByteString IMSession -> FilePath -> IO ()
saveIMHistory sessions fp = void (saveIMHistoryTold sessions fp)

saveIMHistoryTold :: Map.Map BS.ByteString IMSession -> FilePath -> IO (IO SFW.Saved)
saveIMHistoryTold sessions fp =
  catch (SFW.swSaveLinesTold fp SFW.EncUtf8 SFW.NoMkDir $ \putL ->
    putL imHistoryEscapedMarker >>
    mapM_ (\(key, sess) -> do
      let hexKey = concatMap (\b -> let s = showHexByte b in s) (BS.unpack key)
      putL $ "SESSION\t" ++ hexKey ++ "\t"
        ++ T.unpack (isPartnerName sess) ++ "\t"
        ++ (if isGroup sess then "1" else "0") ++ "\t"
        ++ (if isMuted sess then "1" else "0")
      mapM_ (\im -> putL $ "MSG\t"
        ++ escapeIMField (T.unpack (imFrom im)) ++ "\t"
        ++ escapeIMField (T.unpack (imText im)) ++ "\t"
        ++ T.unpack (timeToFile (imTime im)) ++ "\t"
        ++ (if imIsMe im then "1" else "0")
        ) (toList (isMessages sess))
      putL ""
    ) (Map.toList sessions)
  ) (\(e :: SomeException) -> return (return (SFW.SavedNot (show e))))
  where
    showHexByte b = let h = fromIntegral b :: Int
                        hi = h `div` 16; lo = h `mod` 16
                    in [hexChar hi, hexChar lo]
    hexChar n | n < 10    = toEnum (fromEnum '0' + n)
              | otherwise = toEnum (fromEnum 'a' + n - 10)

-- | Load IM history from file.
loadIMHistory :: FilePath -> IO (Map.Map BS.ByteString IMSession)
loadIMHistory fp = do
  exists <- doesFileExist fp
  if not exists then return Map.empty
  else catch
    (do content <- withUtf8File fp ReadMode hGetContents'
        let ls = lines content
            unesc = case ls of
              (l0:_) | takeWhile (/= '\r') l0 == imHistoryEscapedMarker -> unescapeIMField
              _ -> id
        return $ parseBlocks unesc ls Map.empty)
    (\(_ :: SomeException) -> return Map.empty)
  where
    parseBlocks _ [] acc = acc
    parseBlocks unesc (l:rest) acc
      | take 8 l == "SESSION\t" =
          let (msgs, rest') = span (\x -> take 4 x == "MSG\t") rest
              sess = parseSession unesc l msgs
          in case sess of
            Just (key, s) -> parseBlocks unesc (dropWhile null rest') (Map.insert key s acc)
            Nothing -> parseBlocks unesc rest' acc
      | otherwise = parseBlocks unesc rest acc
    parseSession unesc hdr msgLines =
      case splitTabs (drop 8 hdr) of
        (hexKey:name:grp:muted:_) ->
          let key = BS.pack $ parseHexBytes hexKey
              messages = Seq.fromList $ map (parseMsg unesc) msgLines
              sess = IMSession
                { isPartnerName = T.pack name
                , isMessages = messages
                , isScrollBottom = False
                , isUnread = 0
                , isGroup = grp == "1"
                , isWindowOpen = False
                , isTyping = False
                , isOurTyping = False
                , isMuted = muted == "1"
                }
          in if BS.null key then Nothing else Just (key, sess)
        _ -> Nothing
    parseMsg unesc l = case splitTabs (drop 4 l) of
      (from:text:time:isMe:_) ->
        IMMessage (T.pack (unesc from)) (T.pack (unesc text)) (timeFromFile (T.pack time)) (isMe == "1")
      (from:text:time:_) ->
        IMMessage (T.pack (unesc from)) (T.pack (unesc text)) (timeFromFile (T.pack time)) False
      (from:text:_) ->
        IMMessage (T.pack (unesc from)) (T.pack (unesc text)) "" False
      _ -> IMMessage "" (T.pack l) "" False
    splitTabs s = case break (== '\t') s of
      (a, '\t':rest) -> a : splitTabs rest
      (a, _) -> [a]
    parseHexBytes [] = []
    parseHexBytes [_] = []
    parseHexBytes (a:b:rest) =
      let hi = hexVal a; lo = hexVal b
      in if hi >= 0 && lo >= 0
         then fromIntegral (hi * 16 + lo) : parseHexBytes rest
         else parseHexBytes rest
    hexVal c | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
             | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
             | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
             | otherwise = -1

-- | Add a UUID to the watchlist.
guiAddWatch :: GUIState -> String -> IO ()
guiAddWatch gs uuid = do
  modifyIORef' (gsWatchlist gs) $ Set.insert uuid
  wl <- readIORef (gsWatchlist gs)
  saveWatchlist wl "watchlist.txt"

-- | Remove a UUID from the watchlist.
guiRemoveWatch :: GUIState -> String -> IO ()
guiRemoveWatch gs uuid = do
  modifyIORef' (gsWatchlist gs) $ Set.delete uuid
  wl <- readIORef (gsWatchlist gs)
  saveWatchlist wl "watchlist.txt"

-- | Check if a UUID is on the watchlist.
guiIsWatched :: GUIState -> String -> IO Bool
guiIsWatched gs uuid = Set.member uuid <$> readIORef (gsWatchlist gs)

-- | Save watchlist to file (one UUID per line).
saveWatchlist :: Set.Set String -> FilePath -> IO ()
saveWatchlist wl fp =
  catch (saveLines fp SFW.EncLocale SFW.NoMkDir $ \putL ->
    mapM_ (putL) (Set.toList wl)
  ) (\(_ :: SomeException) -> return ())

-- | Load watchlist from file.  Read and closed at once: 'readFile' kept the file open until somebody looked at the list.
loadWatchlist :: FilePath -> IO (Set.Set String)
loadWatchlist fp = do
  exists <- doesFileExist fp
  if not exists then return Set.empty
  else catch
    (do content <- withFile fp ReadMode hGetContents'
        return $ Set.fromList $ filter (not . null) $ lines content)
    (\(_ :: SomeException) -> return Set.empty)

-- | Add a landmark to favorites.
guiAddFavorite :: GUIState -> Landmark -> IO ()
guiAddFavorite gs lm = do
  modifyIORef' (gsFavorites gs) $ \favs ->
    if any (\f -> lmName f == lmName lm) favs then favs else favs ++ [lm]
  guiSaveFavorites gs

-- | Remove a landmark from favorites by index.
guiRemoveFavorite :: GUIState -> Int -> IO ()
guiRemoveFavorite gs idx = do
  modifyIORef' (gsFavorites gs) $ \favs ->
    take idx favs ++ drop (idx + 1) favs
  guiSaveFavorites gs

-- | Save the favorites as they are now, and say so if that fails.
guiSaveFavorites :: GUIState -> IO ()
guiSaveFavorites gs = do
  favs <- readIORef (gsFavorites gs)
  saved <- saveFavorites favs "favorites.txt"
  guiTellSaved gs "Favorites not saved" Nothing [("favorites.txt", saved)]

-- | Save favorites to file. Same format as landmarks: name\tregion\tx\ty\tz ([NOTES-FAVS]: as 'saveFriendNotes')
saveFavorites :: [Landmark] -> FilePath -> IO (IO SFW.Saved)
saveFavorites favs fp = SFW.swSaveLinesTold fp SFW.EncUtf8 SFW.NoMkDir $ \putL ->
  mapM_ (\lm -> putL $
    T.unpack (lmName lm) ++ "\t" ++ T.unpack (lmRegion lm) ++ "\t"
    ++ show (lmX lm) ++ "\t" ++ show (lmY lm) ++ "\t" ++ show (lmZ lm)
  ) favs

-- | Load favorites from file, 0.7.3's too (as 'loadFriendNotes').
loadFavorites :: FilePath -> IO [Landmark]
loadFavorites fp = concatMap (parseLine . T.unpack) <$> SFW.swReadOwnLines fp
  where
    parseLine l = case splitTabs l of
      (name:region:xs:ys:zs:_) ->
        case (readMaybe xs, readMaybe ys, readMaybe zs) of
          (Just x, Just y, Just z) -> [Landmark (T.pack name) (T.pack region) x y z ""]
          _ -> []
      _ -> []
    splitTabs s = case break (== '\t') s of
      (a, '\t':rest) -> a : splitTabs rest
      (a, _) -> [a]

-- ---------------------------------------------------------------------------
-- Corner docking
-- ---------------------------------------------------------------------------

-- | Parse a slot name (case-insensitive).
parseDockSlot :: String -> Maybe DockSlot
parseDockSlot s = case map toLower s of
  "tl" -> Just DockTL; "topleft"     -> Just DockTL
  "bl" -> Just DockBL; "bottomleft"  -> Just DockBL
  "tr" -> Just DockTR; "topright"    -> Just DockTR
  "br" -> Just DockBR; "bottomright" -> Just DockBR
  _    -> Nothing

-- | The QUARTER-DOCK DRAG wire slot, engine -> Haskell (2026-09-14).
--
-- The engine's corner wedges (@renderer_c_api.cpp@, @dock_corner_hit_test@)
-- number the corners in the DECLARATION order of 'DockSlot':
-- @0 = TL, 1 = BL, 2 = TR, 3 = BR@.  Both sides of the wire must agree, and
-- this pair is the only place the mapping is written on this side.
--
-- Note this is NOT the Dock-Manager button order.  The 2x2 button grid in
-- 'Panels.renderDockManager' walks @[DockTL, DockTR, DockBL, DockBR]@ because
-- that is READING order across the grid; it is a widget-layout offset, never a
-- wire value.
{-# INLINE dockSlotFromWire #-}
dockSlotFromWire :: Int -> Maybe DockSlot
dockSlotFromWire 0 = Just DockTL
dockSlotFromWire 1 = Just DockBL
dockSlotFromWire 2 = Just DockTR
dockSlotFromWire 3 = Just DockBR
dockSlotFromWire _ = Nothing

-- | Inverse of 'dockSlotFromWire'.
{-# INLINE dockSlotToWire #-}
dockSlotToWire :: DockSlot -> Int
dockSlotToWire DockTL = 0
dockSlotToWire DockBL = 1
dockSlotToWire DockTR = 2
dockSlotToWire DockBR = 3

-- | Canonical panel name lookup (case-insensitive).
canonPanelName :: String -> Maybe Text
canonPanelName = PanelSpec.canonicalPanelName

-- | Default dock width per panel type (pixels).
panelDockWidth :: Text -> Float
panelDockWidth "WorldMap"     = 700
panelDockWidth "EventSearch"  = 700
panelDockWidth "PeopleSearch" = 700
panelDockWidth "PlacesSearch" = 700
panelDockWidth "GroupSearch"  = 700
panelDockWidth "AreaSearch"   = 700
panelDockWidth "Groups"       = 525
panelDockWidth "Inventory"    = 525
panelDockWidth "IM"            = 525
panelDockWidth "Landmarks"    = 525
panelDockWidth "Preferences"  = 525
panelDockWidth "AboutLand"    = 525
panelDockWidth "RegionInfo"   = 525
panelDockWidth "QuickSearch"  = 525
panelDockWidth "Search"       = 700
panelDockWidth _              = 350

-- | (B) 2026-11-05: the window width a slot share is measured against.  It is Yeuph's 3840 box, so a
-- share x 3840 is exactly the px every slot had before shares, and a legacy @Width.<slot>=<px>@ reads
-- as @px / 3840@.
dockShareBaseW :: Float
dockShareBaseW = 3840

-- | A px width on the 3840 base, as a share (legacy @Width.@ lines, the built-in presets).
pxToDockShare :: Float -> Float
pxToDockShare px = px / dockShareBaseW

-- | The share a panel docks at: today's docked px on the 3840 base (2 x its own default, floor 350),
-- so 0.182 / 0.273 / 0.365 for the 350 / 525 / 700 classes.
panelDockShare :: Text -> Float
panelDockShare panelName = pxToDockShare (max 350 (2 * panelDockWidth panelName))

-- | (B) 2026-11-05, Envy READ OK 47faa006: THE PX WIDTH OF A SLOT AT THIS WINDOW.
--
-- @min (W / 2) (max (350 * s) (share * W))@ for window width W and user UI scale s ('gsUiScale';
-- 1.5 by default at >= 3840 wide).  The floor keeps a slot readable at a small window; the cap keeps a
-- left slot on the left half and a right one on the right ("a BL panel on its own half").  At 3840 x
-- 1.5 every auto-dock width is the px it was (700 / 1050 / 1400); at 1136 x 1 they are 350 / 350 / 414,
-- where they were 700 / 1050 / 1400.  Whole px: the share term is rounded, the cap is the floor of
-- W / 2, so a slot never crosses the middle by a rounding.
dockSlotWidthPx :: Float -> Float -> Float -> Float
dockSlotWidthPx winW s share =
  fromIntegral (min (floor (winW / 2)) (round (max (350 * s) (share * winW))) :: Int)

-- | A slot share for /docks and the Dock Manager, to 3 places ("0.182").
showDockShare :: Float -> String
showDockShare share = show (fromIntegral (round (share * 1000) :: Int) / 1000 :: Double)

-- | Dock a panel to a slot. Removes the panel from any other slot first.
--
-- 2026-09-20 (dC, R95a) — THE SLOT'S WIDTH BELONGS TO ITS CURRENT OCCUPANT.
-- 'dlSlotWidths' was only written when the slot was EMPTY, so a panel docking into
-- a slot that had ever held a narrower one inherited that stale width: WorldMap
-- (panelDockWidth = 700px) into a slot remembered at 350px rendered at exactly HALF
-- its intended width, and kept it across saves.  That is the owner's gate report on
-- the R93c dock fix ("on dock the panel starts at half the width I want"; cf. his
-- 09-15 "panels need to be 2x the size").  Every dock now sets the slot width from
-- the docking panel itself, floor 350.  A manual /dockwidth override therefore lasts
-- until the next dock into that slot — the slot is a property of its occupant.
dockPanel :: IORef DockLayout -> Text -> DockSlot -> IO ()
dockPanel ref panelName slot = modifyIORef' ref $ \dl ->
  let cleaned = Map.filter (/= panelName) (dlSlots dl)
      newSlots = Map.insert slot panelName cleaned
      -- 2026-09-20 (dC, GUI-3): THE DOCKED DEFAULT WIDTH IS 2x THE PANEL'S OWN DEFAULT, floor 350.
      -- The owner has asked for this three times ("panels need to be 2x the size", "it starts
      -- at half the width I want"). The floor keeps a 350px-minimum panel readable; a 700px
      -- panel (WorldMap/search) docks at 1400.
      -- (B) 2026-11-05: stored as that width's share of the 3840 base ('panelDockShare'), so it is
      -- those px on Yeuph's box and the same share of any other window ('dockSlotWidthPx').
      newShares = Map.insert slot (panelDockShare panelName) (dlSlotShares dl)
  in dl { dlSlots = newSlots, dlSlotShares = newShares }

-- | Undock a panel (remove from whichever slot it's in).
undockPanel :: IORef DockLayout -> Text -> IO ()
undockPanel ref panelName = modifyIORef' ref $ \dl ->
  dl { dlSlots = Map.filter (/= panelName) (dlSlots dl) }

-- | Undock all panels.
undockAll :: IORef DockLayout -> IO ()
undockAll ref = writeIORef ref emptyDockLayout

-- | Save dock layout to file.
saveDockLayout :: IORef DockLayout -> FilePath -> IO ()
saveDockLayout ref path = do
  dl <- readIORef ref
  (saveLines path SFW.EncLocale SFW.NoMkDir $ \putL -> do
    mapM_ (\(slot, name) ->
      putL $ "Slot." ++ show slot ++ "=" ++ T.unpack name
      ) (Map.toList (dlSlots dl))
    mapM_ (putL) (dockShareLines dl)
    ) `catch` \(_ :: SomeException) -> pure ()

-- | (B) 2026-11-05: the slot widths as @Share.<slot>=<share>@ lines.  @Width.@ is no longer written; a
-- build older than shares ignores @Share.@ and falls back to the occupant's own px (no broken slot).
dockShareLines :: DockLayout -> [String]
dockShareLines dl =
  ["Share." ++ show slot ++ "=" ++ show share | (slot, share) <- Map.toList (dlSlotShares dl)]

-- | (B) 2026-11-05: the slot shares in a layout file.  A legacy @Width.<slot>=<px>@ reads as @px / 3840@
-- ('pxToDockShare'), exact on Yeuph's box; a @Share.@ line for the same slot wins over it.
dockSharesFromLines :: [String] -> Map.Map DockSlot Float
dockSharesFromLines ls =
  Map.union (Map.fromList (entries "Share." id)) (Map.fromList (entries "Width." pxToDockShare))
  where
    entries prefix conv =
      [ (slot, conv v)
      | l <- ls
      , take (length prefix) l == prefix
      , let (slotStr, eqV) = break (== '=') (drop (length prefix) l)
      , '=':vStr <- [eqV]
      , Just slot <- [readMaybe slotStr :: Maybe DockSlot]
      , Just v <- [readMaybe vStr :: Maybe Float]
      ]

-- | The occupied corners in a layout file.  A panel that may not be docked any more is left out ("Upload a model" could be, before
-- 2026-12-22): the world would still make room for its column, and nothing would be drawn in it.
dockSlotsFromLines :: [String] -> Map.Map DockSlot Text
dockSlotsFromLines ls = Map.fromList
  [ (slot, panel)
  | l <- ls
  , take 5 l == "Slot."
  , let (slotStr, eqName) = break (== '=') (drop 5 l)
  , '=':name <- [eqName]
  , Just slot <- [readMaybe slotStr :: Maybe DockSlot]
  , let panel = T.pack name
  , PanelSpec.panelCanDock panel
  ]

-- | Load dock layout from file.
loadDockLayout :: FilePath -> IO DockLayout
loadDockLayout path = do
  exists <- doesFileExist path
  if not exists then return emptyDockLayout
  else (do
    contents <- withFile path ReadMode hGetContents'
    let ls = lines contents
    return $ DockLayout (dockSlotsFromLines ls) (dockSharesFromLines ls)
    ) `catch` \(_ :: SomeException) -> return emptyDockLayout

-- ---------------------------------------------------------------------------
-- Layout presets
-- ---------------------------------------------------------------------------

layoutDir :: FilePath
layoutDir = "layouts"

-- | Save current dock layout + open panels as a named preset.
saveLayoutPreset :: IORef DockLayout -> IORef (Map.Map Text Bool) -> String -> IO ()
saveLayoutPreset dockRef panelsRef name = do
  dl <- readIORef dockRef
  panels <- readIORef panelsRef
  let fp = layoutDir </> name ++ ".layout"
  -- [SMALLFILE-WRITER]: the layouts/ mkdir runs in the writer's job (MkDir), with the write.
  (saveLines fp SFW.EncLocale SFW.MkDir $ \putL -> do
    -- Save dock slots
    mapM_ (\(slot, pn) ->
      putL $ "Slot." ++ show slot ++ "=" ++ T.unpack pn
      ) (Map.toList (dlSlots dl))
    -- Save dock widths (shares of the window, (B) 2026-11-05)
    mapM_ (putL) (dockShareLines dl)
    -- Save open panels
    mapM_ (\(pn, isOpen) ->
      when isOpen $ putL $ "Panel=" ++ T.unpack pn
      ) (Map.toList panels)
    ) `catch` \(_ :: SomeException) -> pure ()

-- | Load a named layout preset, returning dock layout + panel set.
loadLayoutPreset :: String -> IO (Maybe (DockLayout, [Text]))
loadLayoutPreset name = do
  let fp = layoutDir </> name ++ ".layout"
  -- [SMALLFILE-WRITER] read-through: a preset saved a moment ago may still be queued; its queued text wins.
  mContents <- SFW.swReadString fp
  case mContents of
   Nothing -> return Nothing
   Just contents -> (do
    let ls = lines contents
        openPanels = [T.pack pn | l <- ls
                     , Just pn <- [stripPfx "Panel=" l]]
    return $ Just (DockLayout (dockSlotsFromLines ls) (dockSharesFromLines ls), openPanels)
    ) `catch` \(_ :: SomeException) -> return Nothing
  where
    stripPfx prefix str
      | take (length prefix) str == prefix = Just (drop (length prefix) str)
      | otherwise = Nothing

-- | List available layout presets (names without extension).
-- [SMALLFILE-WRITER]: the disk listing plus presets whose save is still queued, minus those whose delete is.
listLayoutPresets :: IO [String]
listLayoutPresets = do
  files <- SFW.swListDir layoutDir
  return [takeBaseName f | f <- files, takeExtension f == ".layout"]

-- | Delete a named layout preset. [SMALLFILE-WRITER]: the delete is queued behind any pending save of the same
-- preset (so it can never be undone by a late write); True when the preset existed on disk or was queued.
deleteLayoutPreset :: String -> IO Bool
deleteLayoutPreset name = SFW.swDeleteExisting (layoutDir </> name ++ ".layout")

-- | Preferences panel search state.
-- Tracks the search-as-you-type query for finding settings by name.
data PrefsSearchState = PrefsSearchState
  { prfSearchText  :: !(IORef Text)    -- ^ Current search query
  , prfSearchDirty :: !(IORef Bool)    -- ^ True when search text changed
  }

-- | Create a new preferences search state.
{-# INLINE newPrefsSearchState #-}
newPrefsSearchState :: IO PrefsSearchState
newPrefsSearchState = do
  searchRef <- newIORef T.empty
  dirtyRef  <- newIORef False
  return PrefsSearchState
    { prfSearchText  = searchRef
    , prfSearchDirty = dirtyRef
    }

-- ============================================================
-- Voice UI State (appended at EOF per agent rules)
-- ============================================================

-- | A participant entry for voice UI display.
data VoiceParticipantUI = VoiceParticipantUI
  { vpuAgentId     :: !Text       -- ^ Agent UUID string
  , vpuDisplayName :: !Text       -- ^ Display name
  , vpuIsSpeaking  :: !Bool       -- ^ Currently speaking
  , vpuEnergy      :: !Float      -- ^ Voice energy (0-1)
  , vpuGain        :: !Float      -- ^ Per-user volume (0-1)
  , vpuIsMuted     :: !Bool       -- ^ Locally muted
  , vpuIsSelf      :: !Bool       -- ^ This is us
  } deriving (Show)

-- | Voice panel UI state, held separately from GUIState to allow
-- appending at EOF. Stored via IORef in the caller.
data VoiceUIState = VoiceUIState
  { vusConnected     :: !(IORef Bool)                        -- ^ Voice connected
  , vusChannelName   :: !(IORef Text)                        -- ^ Current channel name
  , vusMicMuted      :: !(IORef Bool)                        -- ^ Mic muted
  , vusMicVolume     :: !(IORef Float)                       -- ^ Mic volume 0-1
  , vusSpeakerVolume :: !(IORef Float)                       -- ^ Speaker volume 0-1
  , vusPushToTalk    :: !(IORef Bool)                        -- ^ PTT mode on
  , vusPttActive     :: !(IORef Bool)                        -- ^ PTT key held
  , vusParticipants  :: !(IORef [VoiceParticipantUI])        -- ^ Participant list
  , vusStatusText    :: !(IORef Text)                        -- ^ Status line text
  , vusErrorText     :: !(IORef Text)                        -- ^ Error display
  }

-- | Create new voice UI state with defaults.
{-# INLINE newVoiceUIState #-}
newVoiceUIState :: IO VoiceUIState
newVoiceUIState = do
  connRef  <- newIORef False
  chanRef  <- newIORef ""
  micRef   <- newIORef False
  micVol   <- newIORef 0.5
  spkVol   <- newIORef 0.5
  pttRef   <- newIORef False
  pttAct   <- newIORef False
  partRef  <- newIORef []
  statRef  <- newIORef "Not connected"
  errRef   <- newIORef ""
  return VoiceUIState
    { vusConnected     = connRef
    , vusChannelName   = chanRef
    , vusMicMuted      = micRef
    , vusMicVolume     = micVol
    , vusSpeakerVolume = spkVol
    , vusPushToTalk    = pttRef
    , vusPttActive     = pttAct
    , vusParticipants  = partRef
    , vusStatusText    = statRef
    , vusErrorText     = errRef
    }

-- | Mark voice as connected with a channel name.
{-# INLINE voiceUISetConnected #-}
voiceUISetConnected :: VoiceUIState -> Text -> IO ()
voiceUISetConnected vus chanName = do
  writeIORef (vusConnected vus) True
  writeIORef (vusChannelName vus) chanName
  writeIORef (vusStatusText vus) (T.append "Connected: " chanName)
  writeIORef (vusErrorText vus) ""

-- | Mark voice as disconnected.
{-# INLINE voiceUISetDisconnected #-}
voiceUISetDisconnected :: VoiceUIState -> IO ()
voiceUISetDisconnected vus = do
  writeIORef (vusConnected vus) False
  writeIORef (vusChannelName vus) ""
  writeIORef (vusStatusText vus) "Not connected"
  writeIORef (vusParticipants vus) []

-- | Set mic muted state.
{-# INLINE voiceUISetMicMuted #-}
voiceUISetMicMuted :: VoiceUIState -> Bool -> IO ()
voiceUISetMicMuted vus muted = writeIORef (vusMicMuted vus) muted

-- | Toggle mic mute.
{-# INLINE voiceUIToggleMicMute #-}
voiceUIToggleMicMute :: VoiceUIState -> IO ()
voiceUIToggleMicMute vus = do
  old <- readIORef (vusMicMuted vus)
  writeIORef (vusMicMuted vus) (not old)

-- | Set push-to-talk mode.
{-# INLINE voiceUISetPttMode #-}
voiceUISetPttMode :: VoiceUIState -> Bool -> IO ()
voiceUISetPttMode vus ptt = writeIORef (vusPushToTalk vus) ptt

-- | Set PTT active state (key held/released).
{-# INLINE voiceUISetPttActive #-}
voiceUISetPttActive :: VoiceUIState -> Bool -> IO ()
voiceUISetPttActive vus active = writeIORef (vusPttActive vus) active

-- | Set mic volume.
{-# INLINE voiceUISetMicVolume #-}
voiceUISetMicVolume :: VoiceUIState -> Float -> IO ()
voiceUISetMicVolume vus vol = writeIORef (vusMicVolume vus) (max 0 (min 1 vol))

-- | Set speaker volume.
{-# INLINE voiceUISetSpeakerVolume #-}
voiceUISetSpeakerVolume :: VoiceUIState -> Float -> IO ()
voiceUISetSpeakerVolume vus vol = writeIORef (vusSpeakerVolume vus) (max 0 (min 1 vol))

-- | Add or update a participant in the voice UI.
{-# INLINE voiceUIAddParticipant #-}
voiceUIAddParticipant :: VoiceUIState -> VoiceParticipantUI -> IO ()
voiceUIAddParticipant vus p = do
  parts <- readIORef (vusParticipants vus)
  let filtered = filter (\x -> vpuAgentId x /= vpuAgentId p) parts
  writeIORef (vusParticipants vus) (p : filtered)

-- | Remove a participant from the voice UI.
{-# INLINE voiceUIRemoveParticipant #-}
voiceUIRemoveParticipant :: VoiceUIState -> Text -> IO ()
voiceUIRemoveParticipant vus agentId = do
  parts <- readIORef (vusParticipants vus)
  writeIORef (vusParticipants vus) (filter (\x -> vpuAgentId x /= agentId) parts)

-- | Update speaking state for a participant.
{-# INLINE voiceUIUpdateSpeaking #-}
voiceUIUpdateSpeaking :: VoiceUIState -> Text -> Bool -> Float -> IO ()
voiceUIUpdateSpeaking vus agentId speaking energy = do
  parts <- readIORef (vusParticipants vus)
  let updated = map (\p -> if vpuAgentId p == agentId
                           then p { vpuIsSpeaking = speaking, vpuEnergy = energy }
                           else p) parts
  writeIORef (vusParticipants vus) updated

-- ---------------------------------------------------------------------------
-- BabyGrid P2P texture stats state (appended by GRID agent)
-- ---------------------------------------------------------------------------

-- | Cached BabyGrid swarm statistics for GUI display.
data BabyGridPanelStats = BabyGridPanelStats
  { bgpsConnectedPeers   :: !Int
  , bgpsTexturesServed   :: !Int
  , bgpsTexturesReceived :: !Int
  , bgpsBandwidthSaved   :: !Word64
  , bgpsSwarmRunning     :: !Bool
  } deriving (Show)

-- | Empty BabyGrid stats for initial state.
{-# INLINE emptyBabyGridPanelStats #-}
emptyBabyGridPanelStats :: BabyGridPanelStats
emptyBabyGridPanelStats = BabyGridPanelStats 0 0 0 0 False

-- | Create a new IORef with empty BabyGrid stats.
{-# INLINE newBabyGridPanelStats #-}
newBabyGridPanelStats :: IO (IORef BabyGridPanelStats)
newBabyGridPanelStats = newIORef emptyBabyGridPanelStats

-- | Update the BabyGrid stats in the GUI state.
{-# INLINE guiUpdateBabyGridStats #-}
guiUpdateBabyGridStats :: IORef BabyGridPanelStats -> Int -> Int -> Int -> Word64 -> Bool -> IO ()
guiUpdateBabyGridStats ref peers served received bwSaved running =
  writeIORef ref $! BabyGridPanelStats peers served received bwSaved running

-- ---------------------------------------------------------------------------
-- Group Chat (ChatterBox) session state
-- ---------------------------------------------------------------------------

-- | Per-group-chat session metadata tracked alongside IMSession.
-- Stores participant list, typing indicators, and per-participant mutes.
data GroupChatSession = GroupChatSession
  { gcSessionId        :: !Text                -- ^ ChatterBox session UUID string
  , gcParticipants     :: !(Set.Set Text)       -- ^ Display names of current participants
  , gcParticipantIds   :: !(Map.Map Text Text)  -- ^ agentId → display name mapping
  , gcTypingParticipants :: !(Set.Set Text)     -- ^ Names currently typing
  , gcMutedParticipants  :: !(Set.Set Text)     -- ^ Per-participant mutes (by agent id)
  , gcSessionActive    :: !Bool                 -- ^ True if session start was successful
  } deriving (Show)

{-# INLINE newGroupChatSessions #-}
-- | Create an empty group chat sessions map.
newGroupChatSessions :: IO (IORef (Map.Map BS.ByteString GroupChatSession))
newGroupChatSessions = newIORef Map.empty

{-# INLINE guiAddGroupChatSession #-}
-- | Create or update a group chat session entry when a ChatterBox invitation
-- or session start is received.
guiAddGroupChatSession :: GUIState -> BS.ByteString -> Text -> IO ()
guiAddGroupChatSession gs sessionKey sessionName = do
  modifyIORef' (gsGroupChatSessions gs) $ \sessions ->
    case Map.lookup sessionKey sessions of
      Just _  -> sessions  -- already exists, keep it
      Nothing -> Map.insert sessionKey GroupChatSession
        { gcSessionId = sessionName
        , gcParticipants = Set.empty
        , gcParticipantIds = Map.empty
        , gcTypingParticipants = Set.empty
        , gcMutedParticipants = Set.empty
        , gcSessionActive = True
        } sessions

{-# INLINE guiRemoveGroupChatSession #-}
-- | Remove a group chat session (user left or session ended).
guiRemoveGroupChatSession :: GUIState -> BS.ByteString -> IO ()
guiRemoveGroupChatSession gs sessionKey =
  modifyIORef' (gsGroupChatSessions gs) $ Map.delete sessionKey

-- | [IMC-3] Where we stand with one group's chat.  The grid takes a line (dialog 17) only from somebody who is in the
-- group's session; the way in is a start (dialog 15), which it answers through the event queue.  A line typed before
-- that answer waits here.  Linden's viewer does the same: github.com/secondlife/viewer, release 26.4 (e960123),
-- indra/newview/llimview.cpp:2151 (the start) and :89 (30 seconds), llfloaterimsession.cpp:276 and :809 (the lines).
data GroupJoin
  = GroupAsked !Double [String]   -- ^ the start is out, since when (monotonic seconds); lines waiting, newest first
  | GroupJoined [String]          -- ^ the grid let us in; lines for the next frame, newest first

-- | What to do with a line typed now: send it, let it wait, or let it wait and send the start.
data GroupLineStep = GroupLineGo | GroupLineWait | GroupLineAsk
  deriving (Eq, Show)

groupWaiting :: GroupJoin -> [String]
groupWaiting (GroupAsked _ held) = held
groupWaiting (GroupJoined held)  = held

{-# INLINE guiGroupLine #-}
-- | A line is typed in this group's tab ([] = the person only opened the chat).
guiGroupLine :: GUIState -> BS.ByteString -> Double -> [String] -> IO GroupLineStep
guiGroupLine gs key now line = atomicModifyIORef' (gsGroupJoins gs) $ \m -> case Map.lookup key m of
  Nothing                     -> (Map.insert key (GroupAsked now line) m, GroupLineAsk)
  Just (GroupJoined [])       -> (m, GroupLineGo)
  Just (GroupJoined held)     -> (Map.insert key (GroupJoined (line ++ held)) m, GroupLineWait)
  Just (GroupAsked since held) -> (Map.insert key (GroupAsked since (line ++ held)) m, GroupLineWait)

{-# INLINE guiGroupStartAnswer #-}
-- | The grid answered a start.  After a no: how many lines were waiting; the next line asks again.
guiGroupStartAnswer :: GUIState -> BS.ByteString -> Bool -> IO Int
guiGroupStartAnswer gs key yes = atomicModifyIORef' (gsGroupJoins gs) $ \m ->
  let held = maybe [] groupWaiting (Map.lookup key m)
  in if yes then (Map.insert key (GroupJoined held) m, 0) else (Map.delete key m, length held)

{-# INLINE guiGroupNotJoined #-}
-- | The grid does not count us in this group's chat (it invited us, or refused a line): the next line asks first.
guiGroupNotJoined :: GUIState -> BS.ByteString -> IO ()
guiGroupNotJoined gs key = atomicModifyIORef' (gsGroupJoins gs) $ \m -> case Map.lookup key m of
  Just (GroupJoined []) -> (Map.delete key m, ())
  _                     -> (m, ())

{-# INLINE guiGroupJoinStep #-}
-- | Every frame: the lines whose chat has opened, oldest first, and the chats that did not answer within 30 seconds
-- with the number of lines that waited.  A plain read when nothing waits.
guiGroupJoinStep :: GUIState -> Double -> IO ([(BS.ByteString, [String])], [(BS.ByteString, Int)])
guiGroupJoinStep gs now = do
  joins <- readIORef (gsGroupJoins gs)
  if any ready joins || any late joins
    then atomicModifyIORef' (gsGroupJoins gs) $ \m ->
      ( Map.map (\j -> if ready j then GroupJoined [] else j) (Map.filter (not . late) m)
      , ( [ (k, reverse (groupWaiting j)) | (k, j) <- Map.toList m, ready j ]
        , [ (k, length (groupWaiting j)) | (k, j) <- Map.toList m, late j ] ) )
    else pure ([], [])
  where
    ready (GroupJoined held) = not (null held)
    ready _                  = False
    late (GroupAsked since _) = now - since > 30
    late _                    = False

-- | The tab's line about a chat that did not open: what happened, then what became of the lines typed in it.
groupNotSent :: Text -> Int -> Text
groupNotSent what n = what <> case n of
  0 -> ""
  1 -> " Your message was not sent."
  _ -> " Your last " <> T.pack (show n) <> " messages were not sent."

{-# INLINE guiGroupChatAgentEnter #-}
-- | Record an agent entering a group chat session.
guiGroupChatAgentEnter :: GUIState -> BS.ByteString -> Text -> Text -> IO ()
guiGroupChatAgentEnter gs sessionKey agentId agentName =
  modifyIORef' (gsGroupChatSessions gs) $
    Map.adjust (\gc -> gc
      { gcParticipants = Set.insert agentName (gcParticipants gc)
      , gcParticipantIds = Map.insert agentId agentName (gcParticipantIds gc)
      }) sessionKey

{-# INLINE guiGroupChatAgentLeave #-}
-- | Record an agent leaving a group chat session.
guiGroupChatAgentLeave :: GUIState -> BS.ByteString -> Text -> IO ()
guiGroupChatAgentLeave gs sessionKey agentId =
  modifyIORef' (gsGroupChatSessions gs) $
    Map.adjust (\gc ->
      let name = Map.findWithDefault agentId agentId (gcParticipantIds gc)
      in gc { gcParticipants = Set.delete name (gcParticipants gc)
            , gcParticipantIds = Map.delete agentId (gcParticipantIds gc)
            , gcTypingParticipants = Set.delete name (gcTypingParticipants gc)
            }) sessionKey

{-# INLINE guiSetGroupChatTyping #-}
-- | Set typing indicator for a participant in a group chat session.
guiSetGroupChatTyping :: GUIState -> BS.ByteString -> Text -> Bool -> IO ()
guiSetGroupChatTyping gs sessionKey participantName isTyping =
  modifyIORef' (gsGroupChatSessions gs) $
    Map.adjust (\gc -> gc
      { gcTypingParticipants = (if isTyping then Set.insert else Set.delete)
                                 participantName (gcTypingParticipants gc)
      }) sessionKey

{-# INLINE guiToggleGroupChatParticipantMute #-}
-- | Toggle mute for a specific participant within a group chat session.
guiToggleGroupChatParticipantMute :: GUIState -> BS.ByteString -> Text -> IO ()
guiToggleGroupChatParticipantMute gs sessionKey agentId =
  modifyIORef' (gsGroupChatSessions gs) $
    Map.adjust (\gc ->
      let muted = gcMutedParticipants gc
      in gc { gcMutedParticipants =
                if Set.member agentId muted
                then Set.delete agentId muted
                else Set.insert agentId muted
            }) sessionKey

--------------------------------------------------------------------------------
-- Social enhancements: profile picks, friend rights constants, nearby filter
--------------------------------------------------------------------------------

-- | LL friend rights bitmask: can see online status (bit 0).
friendRightCanSeeOnline :: Int
friendRightCanSeeOnline = 1
{-# INLINE friendRightCanSeeOnline #-}

-- | LL friend rights bitmask: can see on map (bit 1).
friendRightCanSeeMap :: Int
friendRightCanSeeMap = 2
{-# INLINE friendRightCanSeeMap #-}

-- | LL friend rights bitmask: can modify objects (bit 2).
friendRightCanModifyObjects :: Int
friendRightCanModifyObjects = 4
{-# INLINE friendRightCanModifyObjects #-}

-- | Build a compact human-readable label for friend rights.
-- Format: "Online/Map/Edit" with + or - per flag.
friendRightsLabel :: Int -> Int -> Text
friendRightsLabel given has =
  let onG = given .&. friendRightCanSeeOnline /= 0
      mpG = given .&. friendRightCanSeeMap /= 0
      edG = given .&. friendRightCanModifyObjects /= 0
      onH = has .&. friendRightCanSeeOnline /= 0
      mpH = has .&. friendRightCanSeeMap /= 0
      edH = has .&. friendRightCanModifyObjects /= 0
      flag True  = "+"
      flag False = "-"
  in T.pack $ "You:" ++ flag onG ++ "O" ++ flag mpG ++ "M" ++ flag edG ++ "E"
           ++ " Them:" ++ flag onH ++ "O" ++ flag mpH ++ "M" ++ flag edH ++ "E"
{-# INLINE friendRightsLabel #-}

-- | Update the rights a friend has granted to us.
guiSetFriendRightsHas :: GUIState -> String -> Int -> IO ()
guiSetFriendRightsHas gs idStr rights =
  modifyIORef' (gsFriends gs) $ Map.adjust (\fi -> fi { fiRightsHas = rights }) idStr
{-# INLINE guiSetFriendRightsHas #-}

-- | Set profile picks for the currently viewed avatar.
guiSetProfilePicks :: GUIState -> [ProfilePick] -> IO ()
guiSetProfilePicks gs picks = writeIORef (gsProfilePicks gs) picks
{-# INLINE guiSetProfilePicks #-}

-- | Clear profile picks.
guiClearProfilePicks :: GUIState -> IO ()
guiClearProfilePicks gs = writeIORef (gsProfilePicks gs) []
{-# INLINE guiClearProfilePicks #-}

-- | Get profile picks.
guiGetProfilePicks :: GUIState -> IO [ProfilePick]
guiGetProfilePicks gs = readIORef (gsProfilePicks gs)
{-# INLINE guiGetProfilePicks #-}

-- ================================================================
-- Enhanced inventory state (drag-drop, multi-select, tabs)
-- ================================================================

-- | Source of a drag operation.
data InvDragSource
  = DragItem  !String  -- ^ Item UUID being dragged
  | DragFolder !String -- ^ Folder UUID being dragged
  deriving (Show, Eq)

-- | Enhanced inventory state — companion to InventoryState for drag-drop,
-- multi-select, and tabbed browsing features.
data InvEnhancedState = InvEnhancedState
  { invEMultiSelected :: !(IORef (Set.Set String))   -- ^ Set of multi-selected item/folder UUID strings
  , invELastClickId   :: !(IORef (Maybe String))     -- ^ Last clicked item UUID for Shift-range select
  , invEDragSource    :: !(IORef (Maybe InvDragSource)) -- ^ Item/folder currently being dragged
  , invEDragHovering  :: !(IORef (Maybe String))     -- ^ Folder UUID being hovered over during drag
  , invEActiveTab     :: !(IORef Int)                 -- ^ 0=All, 1=Recent, 2=Worn, 3=Search Results, 4=Received
  , invEClipboard     :: !(IORef (Maybe (String, Bool))) -- ^ (UUID, isCut) for cut/copy operations
  , invEExpandSearch  :: !(IORef Bool)               -- ^ Whether to show expanded search options
  , invEReceivedDays  :: !(IORef Int)                -- ^ Received tab window in days (3 / 14 / 30)
  , invEReceivedMine  :: !(IORef Bool)               -- ^ Received tab: include items we created ourselves
  , invEReceivedMemo  :: !(IORef (Maybe (Map.Map String [InvEntry], Int, Bool, (Set.Set String, Set.Set String), Int, ReceivedView, [Text])))  -- ^ (invNodes map as read, days, mine, (invEverRead, invLoading) sets as read, hour bucket, view, each row's "Server date" tooltip): the Received derivation, redone only when a key changes (render thread only)
  }

-- | Create a new enhanced inventory state with default values.
{-# INLINE newInvEnhancedState #-}
newInvEnhancedState :: IO InvEnhancedState
newInvEnhancedState = do
  multiSel   <- newIORef Set.empty
  lastClick  <- newIORef Nothing
  dragSrc    <- newIORef Nothing
  dragHover  <- newIORef Nothing
  activeTab  <- newIORef 0
  clipboard  <- newIORef Nothing
  expandSrch <- newIORef False
  recvDays   <- newIORef 14
  recvMine   <- newIORef False
  recvMemo   <- newIORef Nothing
  return InvEnhancedState
    { invEMultiSelected = multiSel
    , invELastClickId   = lastClick
    , invEDragSource    = dragSrc
    , invEDragHovering  = dragHover
    , invEActiveTab     = activeTab
    , invEClipboard     = clipboard
    , invEExpandSearch  = expandSrch
    , invEReceivedDays  = recvDays
    , invEReceivedMine  = recvMine
    , invEReceivedMemo  = recvMemo
    }

-- | Toggle an item/folder in the multi-select set.
-- If Ctrl is held, add/remove from set. If Shift is held, range-select
-- between last click and current click (caller handles the range logic).
{-# INLINE invEnhToggleMultiSel #-}
invEnhToggleMultiSel :: InvEnhancedState -> String -> Bool -> IO ()
invEnhToggleMultiSel enh uuid isCtrl = do
  if isCtrl
    then do
      sel <- readIORef (invEMultiSelected enh)
      if Set.member uuid sel
        then writeIORef (invEMultiSelected enh) (Set.delete uuid sel)
        else writeIORef (invEMultiSelected enh) (Set.insert uuid sel)
    else do
      -- Single click replaces selection
      writeIORef (invEMultiSelected enh) (Set.singleton uuid)
  writeIORef (invELastClickId enh) (Just uuid)

-- | Clear the multi-select set.
{-# INLINE invEnhClearMultiSel #-}
invEnhClearMultiSel :: InvEnhancedState -> IO ()
invEnhClearMultiSel enh = do
  writeIORef (invEMultiSelected enh) Set.empty
  writeIORef (invELastClickId enh) Nothing

-- | Check if an item/folder UUID is in the multi-select set.
{-# INLINE invEnhIsMultiSelected #-}
invEnhIsMultiSelected :: InvEnhancedState -> String -> IO Bool
invEnhIsMultiSelected enh uuid =
  Set.member uuid <$> readIORef (invEMultiSelected enh)

-- | Begin a drag operation from an item or folder.
{-# INLINE invEnhStartDrag #-}
invEnhStartDrag :: InvEnhancedState -> InvDragSource -> IO ()
invEnhStartDrag enh src = writeIORef (invEDragSource enh) (Just src)

-- | Cancel an in-progress drag operation.
{-# INLINE invEnhCancelDrag #-}
invEnhCancelDrag :: InvEnhancedState -> IO ()
invEnhCancelDrag enh = do
  writeIORef (invEDragSource enh) Nothing
  writeIORef (invEDragHovering enh) Nothing

-- | Complete a drop onto a target folder. Returns the drag source and target.
{-# INLINE invEnhCompleteDrop #-}
invEnhCompleteDrop :: InvEnhancedState -> String -> IO (Maybe InvDragSource)
invEnhCompleteDrop enh targetFolderId = do
  src <- readIORef (invEDragSource enh)
  writeIORef (invEDragSource enh) Nothing
  writeIORef (invEDragHovering enh) Nothing
  return src

-- | Set the active inventory tab.
{-# INLINE invEnhSetActiveTab #-}
invEnhSetActiveTab :: InvEnhancedState -> Int -> IO ()
invEnhSetActiveTab enh tab = writeIORef (invEActiveTab enh) tab

-- ---------------------------------------------------------------------------
-- Avatar Editor panel state (appended at EOF per agent rules)
-- ---------------------------------------------------------------------------
-- The AvatarEditorState type and its constructor live in
-- Viewer.GUI.AvatarEditor to keep PanelState independent.
-- The editor is accessed via a standalone IORef created in the
-- main loop, similar to how AreaSearchState is passed through
-- PanelContext. This avoids modifying GUIState and keeps this
-- file append-only safe for parallel agent work.

-- ===================================================================
-- Build tools state (appended at EOF per agent rules)
-- ===================================================================

-- | State for the Build Tools panel: selected objects, transform values,
-- per-face textures, object contents, terraform brush settings, ruler,
-- and the read-only script viewer.
data BuildState = BuildState
  { bsSelectedObjects :: ![Word32]      -- ^ LocalIDs of selected objects
  , bsActiveTab    :: !Int              -- ^ 0=General, 1=Texture, 2=Contents
  -- Transform fields (current values from selected object)
  , bsPosX         :: !Float
  , bsPosY         :: !Float
  , bsPosZ         :: !Float
  , bsRotX         :: !Float            -- ^ Euler X (degrees)
  , bsRotY         :: !Float            -- ^ Euler Y (degrees)
  , bsRotZ         :: !Float            -- ^ Euler Z (degrees)
  , bsScaleX       :: !Float
  , bsScaleY       :: !Float
  , bsScaleZ       :: !Float
  -- Object info
  , bsObjName      :: !Text             -- ^ Object name (from ObjectProperties)
  , bsObjDesc      :: !Text             -- ^ Object description
  , bsOwnerName    :: !Text             -- ^ Owner display name (resolved from cache)
  , bsPermCopy     :: !Bool
  , bsPermModify   :: !Bool
  , bsPermTransfer :: !Bool
  -- Texture tab
  , bsFaceTextures :: ![LLUUID]         -- ^ Per-face texture UUIDs
  , bsSelectedFace :: !Int              -- ^ Currently selected face index
  , bsColorR       :: !Float            -- ^ Color picker R (0-1)
  , bsColorG       :: !Float            -- ^ Color picker G (0-1)
  , bsColorB       :: !Float            -- ^ Color picker B (0-1)
  -- Object contents
  , bsObjContents  :: ![(Text, Text)]   -- ^ (name, type) pairs
  -- Land tools / terraform
  , bsTerrainBrushSize :: !Float        -- ^ Brush radius (1-20)
  , bsTerrainStrength  :: !Float        -- ^ Brush strength (0.1-10)
  -- Ruler / measurement
  , bsRulerPoints  :: !(Maybe (Float, Float, Float, Float, Float, Float))
                                        -- ^ (x1,y1,z1, x2,y2,z2) or Nothing
  -- Script editor (read-only)
  , bsScriptName   :: !Text             -- ^ Name of the script being viewed
  , bsScriptText   :: !Text             -- ^ Full script source (read-only)
  } deriving (Show)

-- | Default (empty) build state.
{-# INLINE defaultBuildState #-}
defaultBuildState :: BuildState
defaultBuildState = BuildState
  { bsSelectedObjects = []
  , bsActiveTab    = 0
  , bsPosX         = 0
  , bsPosY         = 0
  , bsPosZ         = 0
  , bsRotX         = 0
  , bsRotY         = 0
  , bsRotZ         = 0
  , bsScaleX       = 1
  , bsScaleY       = 1
  , bsScaleZ       = 1
  , bsObjName      = T.empty
  , bsObjDesc      = T.empty
  , bsOwnerName    = T.empty
  , bsPermCopy     = False
  , bsPermModify   = False
  , bsPermTransfer = False
  , bsFaceTextures = []
  , bsSelectedFace = 0
  , bsColorR       = 1
  , bsColorG       = 1
  , bsColorB       = 1
  , bsObjContents  = []
  , bsTerrainBrushSize = 4
  , bsTerrainStrength  = 1
  , bsRulerPoints  = Nothing
  , bsScriptName   = T.empty
  , bsScriptText   = T.empty
  }

-- | Create a new build state IORef.
{-# INLINE newBuildState #-}
newBuildState :: IO (IORef BuildState)
newBuildState = newIORef defaultBuildState

-- | Set the selected objects and populate transform fields from the first.
{-# INLINE guiSetBuildSelection #-}
guiSetBuildSelection :: IORef BuildState -> [Word32] -> Float -> Float -> Float
                     -> Float -> Float -> Float -> Float -> Float -> Float
                     -> IO ()
guiSetBuildSelection bsRef localIds px py pz rx ry rz sx sy sz =
  modifyIORef' bsRef $ \bs -> bs
    { bsSelectedObjects = localIds
    , bsPosX = px, bsPosY = py, bsPosZ = pz
    , bsRotX = rx, bsRotY = ry, bsRotZ = rz
    , bsScaleX = sx, bsScaleY = sy, bsScaleZ = sz
    }

-- | Clear the build selection.
{-# INLINE guiClearBuildSelection #-}
guiClearBuildSelection :: IORef BuildState -> IO ()
guiClearBuildSelection bsRef =
  writeIORef bsRef defaultBuildState

-- | Set object name, description, and permissions from ObjectProperties.
{-# INLINE guiSetBuildObjectProperties #-}
guiSetBuildObjectProperties :: IORef BuildState -> Text -> Text -> Text
                            -> Bool -> Bool -> Bool -> IO ()
guiSetBuildObjectProperties bsRef name desc owner permC permM permT =
  modifyIORef' bsRef $ \bs -> bs
    { bsObjName = name
    , bsObjDesc = desc
    , bsOwnerName = owner
    , bsPermCopy = permC
    , bsPermModify = permM
    , bsPermTransfer = permT
    }

-- | Set per-face texture UUIDs for the texture tab.
{-# INLINE guiSetBuildFaceTextures #-}
guiSetBuildFaceTextures :: IORef BuildState -> [LLUUID] -> IO ()
guiSetBuildFaceTextures bsRef texIds =
  modifyIORef' bsRef $ \bs -> bs { bsFaceTextures = texIds }

-- | Set the object contents list.
{-# INLINE guiSetBuildObjContents #-}
guiSetBuildObjContents :: IORef BuildState -> [(Text, Text)] -> IO ()
guiSetBuildObjContents bsRef items =
  modifyIORef' bsRef $ \bs -> bs { bsObjContents = items }

-- | Set the script name and text for the read-only viewer.
{-# INLINE guiSetBuildScript #-}
guiSetBuildScript :: IORef BuildState -> Text -> Text -> IO ()
guiSetBuildScript bsRef name body =
  modifyIORef' bsRef $ \bs -> bs
    { bsScriptName = name
    , bsScriptText = body
    }

-- | Set one of the ruler points (1 or 2).
{-# INLINE guiSetBuildRulerPoint #-}
guiSetBuildRulerPoint :: IORef BuildState -> Int -> Float -> Float -> Float -> IO ()
guiSetBuildRulerPoint bsRef pointNum x y z =
  modifyIORef' bsRef $ \bs ->
    let cur = bsRulerPoints bs
    in bs { bsRulerPoints = case (pointNum, cur) of
              (1, Nothing)                  -> Just (x, y, z, 0, 0, 0)
              (1, Just (_, _, _, x2, y2, z2)) -> Just (x, y, z, x2, y2, z2)
              (2, Nothing)                  -> Just (0, 0, 0, x, y, z)
              (2, Just (x1, y1, z1, _, _, _)) -> Just (x1, y1, z1, x, y, z)
              _                             -> cur
          }

-- | Clear the ruler measurement.
{-# INLINE guiClearBuildRuler #-}
guiClearBuildRuler :: IORef BuildState -> IO ()
guiClearBuildRuler bsRef =
  modifyIORef' bsRef $ \bs -> bs { bsRulerPoints = Nothing }

-- ---------------------------------------------------------------------------
-- BUILD IDENTITY (yeuph 2026-08-10, morning calibration)
--
-- "surface the build identity on the opengirl bar so I always know what build
-- I am watching". The data already exists: startup shells out to certutil for
-- the exe/DLL sha256 and to git for the branch, and publishes both into the
-- [PROV] CSV header. Nothing surfaced it where a human looking at the screen
-- could read it, so a screenshot could not be attributed to a binary.
--
-- WHY THIS LIVES HERE rather than in PerfTrace (where the provenance record is):
-- Panels.hs already imports PanelState, so the status bar can read it without a
-- new module edge into the very large PerfTrace. OpenGirl.hs also already
-- imports PanelState, so the writer side is free too. One IORef, set once at
-- startup, read once per frame by the status bar.
--
-- The short form matches the convention every leg manifest and every report in
-- this project already uses: FIRST 8 HEX OF THE SHA256, UPPERCASE (the launcher
-- does Get-FileHash .Hash.Substring(0,8), which is uppercase; certutil gives us
-- lowercase, hence the toUpper). Getting this wrong would be worse than not
-- shipping it -- the whole value is that "b:2817C35B" can be grepped straight
-- against a manifest.

-- | Status-bar build identity, e.g. @b:2817C35B\/C98A5482\@master@.
--
-- Initialised to an explicit UNKNOWN rather than empty: the element is
-- always-on, and a silently absent build ID reads as "this build has no
-- identity" instead of "nobody published one yet". Silence is not a state.
{-# NOINLINE buildIdRef #-}
buildIdRef :: IORef Text
buildIdRef = unsafePerformIO (newIORef (T.pack "b:????????/????????"))

-- | Publish this run's build identity from the values the launch manifest
-- already computed. Returns the composed string so the caller can also log it
-- (a leg's stdout is what gets grepped when nobody was watching the screen).
setBuildIdFrom :: String -> String -> String -> IO Text
setBuildIdFrom exeSha dllSha branch = do
  let short s | s `elem` ["", "unavailable", "unknown", "MISSING"] = "????????"
              | otherwise = map toUpper (take 8 s)
      brTag | branch `elem` ["", "unavailable", "unknown", "HEAD"] = ""
            | otherwise = "@" ++ branch
      t = T.pack ("b:" ++ short exeSha ++ "/" ++ short dllSha ++ brTag)
  writeIORef buildIdRef t
  pure t

-- | Read the status-bar build identity. Never fails, never blocks.
getBuildId :: IO Text
getBuildId = readIORef buildIdRef
