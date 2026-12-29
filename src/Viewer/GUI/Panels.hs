{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- B1 §10.1: make duplicate literal widget-ID patterns a hard error on this
-- dispatcher (guard-range overlaps are not flagged; those are caught by review).
{-# OPTIONS_GHC -Werror=overlapping-patterns #-}
-- | Panel rendering functions.
-- Each panel reads GUI state and produces [UICmd] for submitUI.
module Viewer.GUI.Panels
  ( renderAllPanels
  , renderMuteList
  , processUIEvents
  , landmarkPeopleColor
  , PanelContext(..)
  , panelToggleId
  , dockNamedPanel
  , dockNamedPanelDefault
  , noticeDraft
  , noticeTooLong
  , floatNamedPanel
  , floatAllDockedPanels
  , panelFloatWindowName
  , applyBuiltinLayout
  , applyDock
  , scaleDeclaredSizes
  , dockBand
  , dockSlotRect
  , panelsChromeRect
  , panelsChromeDock
  , ChromePlacement(..)
  , panelsChromePlacement -- m31 PANELS_FLOAT_KEEP_GATE (backlog (c), 2026-12-08)
  , chromeRefit -- m31 PANELS_FLOAT_KEEP_GATE G2b re-fit POS + NEG (LEG 2 nit 2, 12-13)
  , panelsChromeMemoKey
  , toolbarTabHeight, toolbarTabFont -- m31 VIEWRECT_GATE G2c tab fit (LEG 2 nit, 12-13)
  , staleForcedKeys
  , forgetRedockedRects -- m31 DOCKBUG_REDOCK_GATE (12-13)
  , renderPanelControl
  , renderVoicePanel
  , renderCommandsDialog -- m31 CHAT_COMMANDS_GATE types every command this window lists (2026-12-22)
  , renderNotificationModal
  , renderPayDialog -- m31 gate PAY section (lane-PAY)
  , renderFriends
  , renderToasts
  , renderIM
  , renderChat -- production renderer used by bounded offline material proof
  , renderInventory -- [INVFILTER] driven directly by app/InvFilterBench.hs (memo checks + timing)
  , deriveInventoryView -- [INV46] the R reference in app/InvFilterBench.hs
  , ellieTextCommands
  , ellieResultCommands
  , renderElliePanel -- ellie-names-selftest
  , ellieDeclaredPlacement -- m31 ELLIE_CENTRE_GATE (backlog (a), 2026-12-08)
  , linkAt
  , openURLInBrowser
  ) where

import Viewer.HudVisibility (hudsHiddenRef, toggleHudsHidden, objectTextHiddenRef, toggleObjectTextHidden)
import Data.IORef
import Data.Word
import Control.Monad (when, forM_, void, unless)
import System.IO (hPutStrLn, hFlush, stderr)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Bits ((.&.))
import Data.Foldable (toList)
import Data.List (sortBy, nub, isPrefixOf, find, intercalate)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Char (isAlphaNum, isMark, isSpace)
import Data.Typeable (typeOf)
import Data.Ord (comparing)
import Numeric (showFFloat)
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime(..))
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds, posixSecondsToUTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Data.Time.LocalTime (getCurrentTimeZone, utcToZonedTime)
import Control.Exception (evaluate, try, SomeException(..))
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek)

import Viewer.Win32 (setClipboardText)
import Viewer.Splash (splashSetWindowed, splashWorldWindow)
import Viewer.ImportApply (clearImportSeen)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr (Ptr, castPtr)
import qualified Data.ByteString as BS
import LLCommon.UUID (LLUUID(..), uuidFromString, uuidBytes, uuidToString)
import qualified Viewer.BuildPackets as BP                   -- [STEP-A] Attach... list ids
import Viewer.Skeleton (attachmentPointNames)                -- [STEP-A] Attach... point names
import LLMessage.RegionHandle (fromRegionHandle)
import Viewer.UITypes
import qualified Data.Text.Encoding as TE
import Viewer.UIFFI (getInputBuf, setInputBuf, getLastInputText, setDockTopInset, setDockBottomInset, getWorkAreaTop, keptBandFor, keptViewRect, getOnAirWidth, getStatusHeight, getDockedPanelIds)
import Viewer.GUI.ViewRect (centralKnown, viewRectFor, lensShiftsFor, wedgeEdges, wedgeBand)
import Renderer.FFI (getViewCentralRect, setLensShift, getPanelsRect)
import Renderer.FFI (rendererSetSSAOEnabled, rendererSetSSAOQuality,
                     rendererGetInputHeight,
                     rendererSetShadowQuality, rendererGetShadowQuality, rendererSetShadowsOff,
                     rendererSetWaterQuality, rendererGetWaterQuality,
                     rendererSetRTShadowsEnabled, rendererSetRTReflectionsEnabled,
                     rendererSetUpscaleEnabled, rendererSetUpscaleSharpness,
                     rendererSetRenderResolution,
                     rendererSetWindowed, rendererIsWindowed,
                     rendererCreateTextureUI, rendererTextureToImGuiId,
                     rendererRTSupported, rendererGetTheme,
                     rendererGetFrameStats, FrameStatsC(..),
                     rendererGetEnginePanelVisible, rendererSetEnginePanelVisible)
import Viewer.GUI.Components (placeWindow)
import Viewer.GUI.FilterBox (filterBoxCmd, readFilterBox, setFilterBox, rowsOrNoMatches, filterCountText)
import Viewer.GUI.CrashConsent (crashConsentAllowed, consentIdPref)
import Viewer.Maturity (maturityRows)   -- [MATURITY] Duet 139: "Content I want to see" (Privacy tab)
import Viewer.GUI.BetaPref (autoUpdateRows)   -- [BETAGATE] the auto-update opt-out (Network tab)
import Viewer.MapSharp (MapSharpSetting(..), setMapSharpSetting, mapSharpHeapMB, mapSharpAutoForHeapMB, mapSharpEnvOverride)  -- MAT S3
import Viewer.GUI.PanelContext (PanelContext(..))
import Viewer.GUI.StatusBar
import qualified Viewer.GUI.Broadcast as Broadcast
import qualified Viewer.GUI.ParcelMediaForm as PMF
import qualified Viewer.GUI.ProfileEdit as ProfileEdit
import qualified Viewer.GUI.LandRows as LandRows
import qualified Viewer.GUI.EllieRows as EllieRows
import qualified Viewer.ParcelMusicCore as PMC
import qualified Viewer.NameLookup as NL
import qualified Viewer.IMDialog as IMD
import Viewer.GUI.PanelState
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.ScriptPrompts as ScriptPrompts
import Viewer.BetaGate (clipUtf8)
import Viewer.CameraDefaults (cameraOpenButton, cameraPanelBody, handleCameraDefaultEvent, saveCameraDefaults)
import Viewer.AvatarPrefs
  (avatarsOpenButton, avatarsPanelBody, handleAvatarPrefEvent, saveAvatarPrefs)
import Viewer.CameraWall (CameraWallKnobs(..), collisionCameraOpenButton, collisionCameraPanelBody, handleCameraWallEvent)
import Viewer.GraphicsPrefs
  ( advancedGraphicsOpenButton, advancedGraphicsPanelBody, waterQualitySection
  , handleGraphicsPrefEvent, applyGraphicsKnobs )
import Viewer.InventoryModel
import Viewer.InventoryDerived (InvDerived(..))
import Viewer.GUI.InventoryRows
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.Release as Release   -- [RELEASE] TPV-FIX item 7: the About window's version line
import qualified Viewer.NetworkCapture as NetCap   -- [CAPTURE] the REC badge's state (no GUI import there: no cycle)
import qualified Viewer.GUI.CameraGuide as CameraGuide
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.Library as Lib
import qualified Viewer.GroupNoticeBody as GNB
import qualified Viewer.ScriptPermissions as SP
import Viewer.PickDesc (pickDescView)
import qualified Viewer.AnnotationTool as Annot
import Viewer.GUI.AreaSearch
import Viewer.GUI.UploadPanel (chooseFile, renderUploadPanel, uploadPanelEvent)
import qualified Viewer.GUI.UploadWindow as Upload
import Viewer.GUI.EventSearch (renderEventSearch, renderEventDetail)
import Viewer.GUI.PeoplePanel (renderPeoplePanel, viewportWindowRect, placeViewportWindow)
import Viewer.GUI.TieredFilter (tieredFilter)
import Viewer.GUI.PlacesSearch (renderPlacesSearch)
import Viewer.GUI.GroupSearch (renderGroupSearch)
import Viewer.SceneTypes (SceneObject)
import qualified Viewer.Frame.AvatarBudget as AvBudget
import qualified Viewer.Frame.BottleneckMap as BMAP   -- [BMAP] core-utilisation readout
import qualified Viewer.DiskCacheCap as DCC           -- [DISKGUARD-UI] the free-disk guard's Preferences line
import Viewer.HudLock (hudIsLocked)
import qualified Viewer.Ellie.Types as Ellie
import qualified Viewer.Ellie.Notice as EllieNotice
import qualified Viewer.Ellie.Providers as EllieProviders
import Viewer.GUI.Emoji (replaceEmoji, emojiList)
import Viewer.GUI.WorldMap (renderWorldMapPanel, mapDefaultCanvas, worldMapCanvasFor)
import Viewer.GUI.ChatPanel (ChatBoxes, chatBoxes, chatBoxLine, chatWindowSize, imClearCmds, renderGroupChatPanel, handleGroupChatEvent)
import Viewer.GUI.BuildTools (renderBuildTools, renderLandTools)
import Viewer.GUI.UnifiedSearch (renderUnifiedSearch, searchSplitterId, searchDetailDrag)
import Viewer.GUI.PeopleSearch (peopleSplitterId, peopleDetailDrag)

-- | Panel name → checkbox toggle ID mapping.
-- Console=2001, Chat=2002, Friends=2003, Nearby=2004, AreaSearch=2005, Perf=2006
panelToggleId :: Text -> Word32
panelToggleId name = maybe 0 id (PanelSpec.panelToggleIdMaybe name)

-- | Default cascade position for undocked panels.
-- Each panel gets a unique offset based on its toggle ID to avoid overlap.
panelCascadePos :: Word32 -> (Float, Float)
panelCascadePos pid =
  let slot = fromIntegral (pid `mod` 12) :: Float
      baseX = 120 + slot * 35
      baseY = 80 + slot * 30
  in (baseX, baseY)

-- | Screen geometry keeps its historical HiDPI baseline. The user scale belongs
-- to fonts and widget chrome; movable windows and dock slots retain their sizes.
-- Edge strips are an exception: their height must fit the scaled content row.
panelGeometryScale :: Float
panelGeometryScale = 1.5

-- | PIN_RENDER layout: round strip heights up to whole pixels, matching the
-- bottom anchor and the engine dock reserve. uiScale is the effective 1.5x scale.
{-# INLINE stripHeight #-}
stripHeight :: Float -> Float -> Float
stripHeight baseline uiScale = fromIntegral (ceiling (baseline * uiScale) :: Int)

-- | The LIVE dock band the corner quadrants are cut from, in pixels: (topY, botY).
-- Top = the engine-published work-area top (menu-bar bottom, refreshed every
-- frame) plus the status-bar strip when it is shown, which is exactly the top
-- reserve 'renderAllPanels' sends via setDockTopInset.  Bottom = the bottom-bar
-- strip when the toolbar is shown.
--
-- The old corner-dock transform baked @46 * 1.5@ / @48 * 1.5@ in.  Those only
-- matched at the default #10 UI scale; at 0.5x or 2x the quadrants floated off
-- the bars — the same stale-1.5 trap the 09-13 HUD hit-test fix removed.  At
-- the default scale this band is the one the transform has always used.
{-# INLINE dockBand #-}
dockBand :: Float   -- ^ getWorkAreaTop (engine-published menu-bar bottom)
         -> Float   -- ^ effective UI scale (1.5 baseline * gsUiScale)
         -> Bool    -- ^ status bar shown
         -> Bool    -- ^ bottom toolbar shown
         -> Float   -- ^ window height
         -> (Float, Float)
dockBand workTop uiScale statsOpen toolbarOpen winH =
  ( workTop + (if statsOpen then stripHeight 24 uiScale else 0)
  -- 2026-09-20 (dC, R95a) — THE BAND'S BOTTOM IS THE BOTTOM BAR'S OWN TOP EDGE.
  -- The owner's gate on the R93c dock fix: "it stops one bar-height short of the
  -- bottom bar (fill to it)".  The historical 48*uiScale = 72px reserve also
  -- budgeted the favourites row, while renderBottomBar draws at
  -- winH - stripHeight 23 uiScale (35px at 1.5x): a bottom corner slot therefore
  -- ended 37px — exactly one toolbar height — above the bar, which is what he saw.
  -- This is the same reserve setDockBottomInset publishes to the engine dockspace
  -- (minus its 2px tuck-behind), so a corner slot and a native dock agree.
  --
  -- KNOWN INTERACTION, stated rather than hidden: when the FAVOURITES row is shown
  -- it draws ABOVE the toolbar (renderFavoritesBar: winH - 28*scale - 58*scale), so a
  -- bottom corner slot now reaches the toolbar and the favourites row overlays its
  -- last ~40px.  He asked for the fill; if that overlay is wrong on screen the fix is
  -- to add that row's height here while it is visible, not to restore 48.
  , winH - (if toolbarOpen then stripHeight 23 uiScale else 0)
  )

-- | Render all open panels. Returns the full [UICmd] list for submitUI.
-- | Compute the rectangle for a corner dock slot.  Returns (x, y, w, h).
--
-- QUARTER DOCKING: a corner slot is one QUADRANT of the dock band — half its
-- height, anchored to that corner — never the full vertical edge.
--
-- (B) 2026-11-05: the width is the slot's SHARE of the window through 'dockSlotWidthPx' (uiS = the
-- user UI scale, 'gsUiScale'); with no stored share, the occupant's own px on the 3840 base.
dockSlotRect :: Float -> Float -> Float -> Float -> DockLayout -> DockSlot -> (Float, Float, Float, Float)
dockSlotRect topY botY winW = dockSlotRectIn (0, winW) topY botY winW

-- | G2b (lane-GUI 2026-12-13): the same quadrant, cut from a band whose horizontal extent is
-- @(x0, x1)@ — the world (central dock) node's — instead of the whole window, so a wedge next to a
-- native left/right dock starts at that dock's edge and never sits behind it. The width is still the
-- slot's share of the WINDOW ('dockSlotWidthPx'), so a native dock does not shrink the wedge.
dockSlotRectIn :: (Float, Float) -> Float -> Float -> Float -> Float -> DockLayout -> DockSlot
               -> (Float, Float, Float, Float)
dockSlotRectIn (x0, x1) topY botY winW uiS dl slot =
  let halfH = (botY - topY) / 2
      share = case Map.lookup slot (dlSlotShares dl) of
                Just sh -> sh
                Nothing -> case Map.lookup slot (dlSlots dl) of
                             Just pn -> pxToDockShare (panelDockWidth pn)
                             Nothing -> pxToDockShare 350
      slotW = dockSlotWidthPx winW uiS share
  in case slot of
    DockTL -> (x0,         topY,          slotW, halfH)
    DockBL -> (x0,         topY + halfH,  slotW, halfH)
    DockTR -> (x1 - slotW, topY,          slotW, halfH)
    DockBR -> (x1 - slotW, topY + halfH,  slotW, halfH)

-- | GUI-6 (2026-09-20, dC): THE PANELS PANEL LAUNCHES DOCKED, FULL-HEIGHT, ON THE LEFT.
--
-- "Panels" is a CHROME surface in the manifest (PanelSpec.chrome: NotDockable, and no
-- toggle id), so it can never enter the corner-slot layout -- making it Dockable would
-- change the dockable inventory, the Dock Manager rows and the migration count for every
-- OTHER surface.  The owner's ask is geometric, so it gets the geometry with the same
-- discipline the corner slots use (R93c): force the rect ONCE per geometry change,
-- memoised in gsDockApplied under the panel's own name, never as a per-frame law, or the
-- window could not be dragged or resized at all.
-- Backlog (c) (2026-12-08): no longer once per geometry change. The launch is FirstUseEver
-- (a saved spot wins), a toggle forces the column once, and nothing else re-forces it;
-- see 'panelsChromePlacement'.
--
-- Width follows the owner's docked-width rule (2 x the panel's own default, floor 350).
-- panelDockWidth "Panels" falls through to the 350 floor, so the column is 700px.
-- (B) 2026-11-05: that is the DEFAULT SHARE of the window, like a corner slot ('dockSlotWidthPx'):
-- 700 px at 3840 x 1.5, 350 at 1136 x 1.
{-# INLINE panelsChromeRect #-}
panelsChromeRect :: Float -> Float -> Float -> Float -> (Float, Float, Float, Float)
panelsChromeRect winW uiS topY botY =
  (0, topY, dockSlotWidthPx winW uiS (panelDockShare "Panels"), botY - topY)

-- | The 'gsDockApplied' key the chrome LAUNCH rect is memoised under.  It shares that map with the
-- corner-slot rects but not their lifecycle: it is not a dock slot, so the stale-slot sweep must
-- never drop it.
panelsChromeMemoKey :: Text
panelsChromeMemoKey = "Panels"

-- | Which force-once memo keys are STALE and must be forgotten so a re-dock forces its rect again.
--
-- A SLOT key is stale once its panel has left every slot.  THE CHROME LAUNCH KEY IS NEVER STALE
-- HERE: only 'guiTogglePanel' clears it (with gsPanelsRelaunch, which is what re-launches the
-- panel at the column; backlog (c)).
--
-- GUI-6 FIX (2026-09-20, dC -- owner's gate on MASTER CAND 2).  This sweep used to be written
-- inline as @[n | n <- keys, not (Set.member n liveSlots)]@, which dropped "Panels" EVERY FRAME
-- (chrome is never in 'dlSlots'), so 'panelsChromeDock' re-emitted SetWindowPosAlways +
-- SetWindowSizeAlways on every frame -- the exact per-frame law the R93c comment above forbids --
-- and the panel could not be dragged, resized or tabbed into another window.  That is the owner's
-- report: "must be movable, resizable and tabbable into other panels like any other panel".
staleForcedKeys :: Set.Set Text -> [Text] -> [Text]
staleForcedKeys liveSlots keys =
  [n | n <- keys, n /= panelsChromeMemoKey, not (Set.member n liveSlots)]

-- | DOCKBUG (lane-GUI 2026-12-13, Envy GO on DOCKBUG_PAPER 10DDBEDB). The owner, alpha 6: "sometimes the
-- docking breaks and the window snaps to this part of the screen. After this happens docking for it is
-- broken for the session, at least in that corner."
--
-- Every dock request is sent as 'FloatWindow' ('placementCmd'), and the engine's float handler moves the
-- window to its cascade spot (work area x 0.18, y 0.14). The slot rect overrides that on the same frame
-- only when the force-once memo MISSES. A request into the corner the panel already holds, at an unchanged
-- window size, HIT it: no rect, so the window sat at the cascade spot while the slot still claimed it, and
-- every retry into that corner did the same. Another corner worked (new rect, new key). His log: six
-- identical Chat -> DockBL requests; dock_layout.txt still had Slot.DockBL=Chat at exit.
--
-- So every panel with a dock request this frame forgets its memo key, and the request always lands in the
-- slot rect. A float request forgets nothing, and frames with no request keep the R93c rule (no re-force,
-- so the owner can still drag a docked panel).
-- PIN class: PIN_RENDER (called from renderAllPanels on hs-render, before the frame reads the memo).
{-# INLINE forgetRedockedRects #-}
forgetRedockedRects :: [PanelPlacementRequest] -> Map.Map Text a -> Map.Map Text a
forgetRedockedRects reqs applied = foldr Map.delete applied [p | RequestPanelDock p _ _ <- reqs]

-- | Backlog (c) (Envy GO 2026-12-08, PANELS_FLOAT_KEEP_DESIGN_r2): WHEN the chrome's launch rect is sent,
-- and how.  It was sent as the Always pair whenever the memo was absent or differed from this frame's
-- band, i.e. at every session start, again on frame 2 (the work-area top lags one frame), and on every
-- window / UI-scale / status-bar / toolbar change.  W4 (51f3cf3f4) keeps a DOCKED Panels in its node,
-- but a FLOATING Panels was pulled back to the column each time -- the one panel that did not keep the
-- spot the owner gave it ("movable, resizable and tabbable ... like any other panel", GUI-6).
--
--   * session launch (no memo, no relaunch asked)  -> 'ChromeLaunchFirstUse': SetWindowPos/SetWindowSize,
--     which the engine applies FirstUseEver, so a spot saved in the layout file wins, docked or floating;
--     with no saved spot the column is used, as before.
--   * a toggle (guiTogglePanel sets gsPanelsRelaunch) -> 'ChromeRelaunchForce': the Always pair, once.
--     The GUI-6 reopen rule, unchanged, and the way back to the column for a floating Panels.
--   * placed this session                          -> 'ChromeKeep': nothing is sent; no band re-force.
--     Envy ruling (b) 2026-12-08: a floating Panels stays put on a resize or scale change.
data ChromePlacement = ChromeKeep | ChromeLaunchFirstUse | ChromeRelaunchForce
  deriving (Eq, Show)

{-# INLINE panelsChromePlacement #-}
panelsChromePlacement :: Bool -> Bool -> ChromePlacement
panelsChromePlacement _     True  = ChromeRelaunchForce
panelsChromePlacement False False = ChromeLaunchFirstUse
panelsChromePlacement True  False = ChromeKeep

-- | G2b (LEG 2 nit 2, Envy 12-13): re-fit a PLACED Panels column to a changed dock band only while it
-- still sits at the rect it was placed at. @memo@ = the rect last placed ('panelsChromeMemoKey'), @live@ =
-- the column's rect last frame and whether it was docked (Nothing = not drawn), @new@ = this frame's
-- launch rect. A column the user moved or resized (live off the memo by more than 2 px), a docked one, or
-- an unchanged band stays put: the 12-08 ruling (b) for a user-placed column holds. The leg's case: Chat
-- docked under an untouched column left Chat's buttons behind it until Panels was toggled.
{-# INLINE chromeRefit #-}
chromeRefit :: Maybe (Int, Int, Int, Int) -> Maybe ((Float, Float, Float, Float), Bool) -> (Int, Int, Int, Int)
            -> Bool
chromeRefit (Just memo@(mx, my, mw, mh)) (Just ((lx, ly, lw, lh), docked)) new =
  not docked && memo /= new
    && all (\(m, l) -> abs (fromIntegral m - l) <= 2) [(mx, lx), (my, ly), (mw, lw), (mh, lh)]
chromeRefit _ _ _ = False

-- | PIN class: PIN_RENDER (renderAllPanels on hs-render; reads and writes gsDockApplied and
-- gsPanelsRelaunch there only, and reads the engine's last-frame Panels rect there).  @applied@ is the
-- frame's memo snapshot: its PRESENCE picks the placement; its RECT is compared only by 'chromeRefit'.
panelsChromeDock :: GUIState -> Float -> Float -> Float -> Float -> Map.Map Text (Int, Int, Int, Int)
                 -> [UICmd] -> IO [UICmd]
panelsChromeDock gs winW uiS topY botY applied cmds = do
  relaunch <- readIORef (gsPanelsRelaunch gs)
  let (dx, dy, dw, dh) = panelsChromeRect winW uiS topY botY
      key = (round dx, round dy, round dw, round dh) :: (Int, Int, Int, Int)
      place pair = do
        modifyIORef' (gsDockApplied gs) (Map.insert panelsChromeMemoKey key)
        writeIORef (gsPanelsRelaunch gs) False
        pure (pair ++ filter (not . isWinPosOrSize) cmds)
  case panelsChromePlacement (Map.member panelsChromeMemoKey applied) relaunch of
    ChromeKeep           -> do
      live <- getPanelsRect
      if chromeRefit (Map.lookup panelsChromeMemoKey applied) live key
        then place [SetWindowPosAlways dx dy, SetWindowSizeAlways dw dh]
        else pure cmds
    ChromeLaunchFirstUse -> place [SetWindowPos dx dy, SetWindowSize dw dh]
    ChromeRelaunchForce  -> place [SetWindowPosAlways dx dy, SetWindowSizeAlways dw dh]
  where
    isWinPosOrSize (SetWindowPos _ _)        = True
    isWinPosOrSize (SetWindowSize _ _)       = True
    isWinPosOrSize (SetWindowPosAlways _ _)  = True
    isWinPosOrSize (SetWindowSizeAlways _ _) = True
    isWinPosOrSize _                         = False

-- | Apply dock position/size override to a named panel's UICmd list.
-- Strips existing SetWindowPos/SetWindowSize and prepends Always variants.
applyDock :: Float -> Float -> Float -> Float -> DockLayout -> Text -> [UICmd] -> [UICmd]
applyDock topY botY winW = applyDockIn (0, winW) topY botY winW

-- | 'applyDock' over a band with horizontal extent @(x0, x1)@ ('dockSlotRectIn', G2b).
applyDockIn :: (Float, Float) -> Float -> Float -> Float -> Float -> DockLayout -> Text -> [UICmd] -> [UICmd]
applyDockIn xs topY botY winW uiS dl panelName cmds =
  case findSlotForPanel dl panelName of
    Nothing -> cmds
    Just slot ->
      let (dx,dy,dw,dh)=dockSlotRectIn xs topY botY winW uiS dl slot
      in placeWindow dx dy dw dh cmds

-- | Find which slot (if any) a panel is docked in.
findSlotForPanel :: DockLayout -> Text -> Maybe DockSlot
findSlotForPanel dl name =
  case [s | (s, n) <- Map.toList (dlSlots dl), n == name] of
    (s:_) -> Just s
    []    -> Nothing

-- | GUI-1 (2026-09-20): the panel's OWN declared default size, as a force-once size command.
--
-- A dockable panel's cmd list starts with its own `SetWindowSize w h` (FirstUseEver). On a pull-out
-- that command can never take effect -- the window already exists at the dock node's size -- so this
-- rewrites it to `SetWindowSizeAlways` and strips the other size commands, exactly as `applyDock`
-- rewrites the slot rect. Returns Nothing when the panel declares no size (nothing to restore).
floatSizeOnce :: [UICmd] -> Maybe [UICmd]
floatSizeOnce cmds =
  case [(w, h) | SetWindowSize w h <- cmds] of
    ((w, h) : _) -> Just (SetWindowSizeAlways w h : filter (not . isWinSize) cmds)
    [] -> case [c | c@(Kit KitBroadcastWindowSize _ _ _ _ _) <- cmds] of
      (_:_) -> Just (map forceFontSize cmds)
      [] -> Nothing
  where
    -- The native font-sized default has the same one-shot pull-out rule.
    forceFontSize (Kit KitBroadcastWindowSize _ label scale w h) =
      Kit KitBroadcastWindowSize 1 label scale w h
    forceFontSize other = other
    isWinSize (SetWindowSize _ _)             = True
    isWinSize (SetWindowSizeAlways _ _)       = True
    isWinSize (SetWindowSizeOnAppearance _ _) = True
    isWinSize _                               = False

-- | S3 AT ANY UI SCALE (lane-ALPHA 2026-11-05, Envy [9af6e6] ruling (a)). The S3 declared sizes, minimums and
-- child reserves are pixels measured at UI scale 1, but the engine applies them as raw pixels
-- (renderer_c_api.cpp:2576 window size, :2680 BeginChild) while the theme and the font grow with the scale
-- (ScaleAllSizes(1.5 s), overlay_system.cpp:663; font 20 s, :673). The scale is 1.5 by default on any screen
-- >= 3840 wide (PanelState.hs:3292-3293), where Emoji's 44 px footer reserve fell ~4 px short (an outer
-- scrollbar) and the rest of S3 was 2/3 of its intended size. Multiplying by the user scale s keeps each
-- panel's layout what it is at scale 1. Only what S3 declared is scaled: a positive child size is content
-- geometry (the World Map canvas is 500 x 500 in its own draw units), and SetWindowSizeAlways is a slot rect
-- or a HUD already in screen pixels. OPT-IN per panel (s3ScaledPanels): AboutLand, Preferences, DJ and People
-- size themselves from the scale already and must not be scaled twice.
{-# INLINE scaleDeclaredSizes #-}
scaleDeclaredSizes :: Float -> [UICmd] -> [UICmd]
scaleDeclaredSizes s
  | s == 1    = id
  | otherwise = map go
  where
    go (SetWindowSize w h)             = SetWindowSize (w * s) (h * s)
    go (SetWindowSizeOnAppearance w h) = SetWindowSizeOnAppearance (w * s) (h * s)
    go (SetWindowMinSize w h)          = SetWindowMinSize (w * s) (h * s)
    go (BeginChild t w h b)            = BeginChild t (reserve w) (reserve h) b
    go (BeginChildSpaced t w h b k)    = BeginChildSpaced t (reserve w) (reserve h) b k
    go c                               = c
    reserve v = if v < 0 then v * s else v   -- negative = "all but v px", the S3 footer reserves

-- | The dockable panels whose sizes S3 declared at scale 1 (72106d438, 8087c9ec6, 8a88d8726, 964769ff8).
-- Emoji and QuickActions (not routed through 'dock') and RLV (Frame/PanelSubmit.hs) are scaled at their calls.
s3ScaledPanels :: Set.Set Text
s3ScaledPanels = Set.fromList ["Friends", "Groups", "Perf", "Derender", "Worn", "RecentItems", "Network", "Outfits"]

renderAllPanels :: GUIState -> PanelContext -> IO [UICmd]
renderAllPanels gs ctx = do
  uiScale <- (1.5 *) <$> readIORef (gsUiScale gs)
  -- The engine publishes the live work-area top (menu-bar bottom) every frame.
  -- The corner-dock quadrants are cut from THAT band, not from a baked 1.5x.
  keptBandFor (pcWinWidth ctx, pcWinHeight ctx)   -- [KEEPPLACE] before the first of the two measurements is read
  workAreaTopPx <- getWorkAreaTop
  measuredStatusHeight <- getStatusHeight
  haveStatusSession <- statusSessionKnown <$> readIORef (gsOurAgentId gs)
  panels <- readIORef (gsPanelOpen gs)
  dl <- readIORef (gsDockLayout gs)
  placementRequests <- atomicModifyIORef' (gsPanelPlacementRequests gs) (\pending -> ([], pending))
  -- DOCKBUG (12-13): a dock request always re-forces its slot rect; see 'forgetRedockedRects'.
  unless (null placementRequests) $
    modifyIORef' (gsDockApplied gs) (forgetRedockedRects placementRequests)
  appliedSlots <- readIORef (gsDockApplied gs)
  appliedFloatSizes <- readIORef (gsFloatSizeApplied gs)
  -- G2 / G2b (lane-GUI 12-13): the world (central dock) node's rect from the last UI frame.
  centralRaw <- keptViewRect =<< getViewCentralRect
  toolbarCollapsed <- readIORef (gsToolbarCollapsed gs)  -- G2c
  -- GUI-1: the panels pulled out THIS frame (they are the ones that must not inherit a
  -- dock node's size).
  let justFloatedNow = Set.fromList [p | RequestPanelFloat p <- placementRequests]
  let isOpen name = Map.findWithDefault False name panels
      statusVisible = isOpen "StatsBar" && haveStatusSession
      statusReserve = statusDockReserve statusVisible (uiScale / 1.5) measuredStatusHeight
      winW = pcWinWidth ctx
      winH = pcWinHeight ctx
      -- (B) 2026-11-05: the user UI scale the slot floor is x ('dockSlotWidthPx'); uiScale is 1.5 x it.
      userS = uiScale / 1.5
      -- G2b (lane-GUI 12-13): the corner-wedge band is the world node's extent when it is known, so a
      -- wedge panel next to a native bottom/left dock stops at that dock's edge and resizes with it
      -- ("hiding the vertical panel behind the horizontal ... doesn't resize properly"). Before the
      -- first in-world frame it is the bar-to-bar band across the whole window, as before.
      central = centralKnown centralRaw
      -- The status contribution has already been measured, including wraps.
      barBand0 = dockBand (workAreaTopPx + statusReserve) uiScale False (isOpen "Toolbar") winH
      -- G2c: a hidden bar leaves only its tab strip at the bottom.
      barBand | isOpen "Toolbar" && toolbarCollapsed = (fst barBand0, winH - toolbarTabHeight uiScale)
              | otherwise = barBand0
      (bandXs, (dockTopY, dockBotY)) = wedgeBand winW barBand central
      -- ── QUARTER DOCK: FORCE THE SLOT RECT ONCE PER GEOMETRY CHANGE, NOT EVERY FRAME ──────
      -- 2026-09-19 (dC, R93c), from the owner's own report: "I need to be able to drag it
      -- around ... if I try to resize it, it snaps back ... I can't grab it".
      --
      -- 'applyDock' below emits SetWindowPosAlways + SetWindowSizeAlways.  Emitted EVERY
      -- frame that is not a layout, it is a law: ImGui re-applies the rect on each Begin, so
      -- every drag is undone on the next frame, every resize snaps back, and the window can
      -- never be moved into another panel — while every UN-docked panel behaves normally,
      -- because its own SetWindowPos is FirstUseEver and therefore yields to the user.
      --
      -- The slot rect is geometry, not a per-frame law.  Force it when the rect the slot
      -- computes CHANGES — a new assignment via /dock, a Dock-Manager button or a corner
      -- drop, a restored layout, a viewport or dock-band resize — and otherwise leave the
      -- window alone so the owner owns it, exactly like an un-docked panel.
      -- GUI-1 (2026-09-20): A PULLED-OUT PANEL COMES BACK AT ITS OWN DEFAULT SIZE.
      --
      -- The owner: a panel tabbed into another window "keeps that window's size when pulled out".
      -- Mechanism, read out of the tree: the float hand-off (renderer_apply_window_float, opcode 56)
      -- sets POSITION only, and the panel's own SetWindowSize w h below carries
      -- ImGuiCond_FirstUseEver -- which cannot apply to a window that ALREADY EXISTS at the dock
      -- node's size. So the node's size survives the pull-out for ever.
      --
      -- The slot rect is forced once per geometry change (applyDock + gsDockApplied); the panel's OWN
      -- default size gets the same treatment here: force it once on the pull-out frame, and clear the
      -- mark when the panel is docked again so a later pull-out re-applies.
      -- S3 AT ANY UI SCALE: the S3-sized panels' sizes, minimums and reserves x the user scale (uiScale here is
      -- 1.5 x it), before the float/slot rules below see them. See 'scaleDeclaredSizes'.
      dock name c0 =
        let c = if Set.member name s3ScaledPanels then scaleDeclaredSizes (uiScale / 1.5) <$> c0 else c0
        in case findSlotForPanel dl name of
          Nothing -> do
            cmds <- c
            case floatSizeOnce cmds of
              Just cmds' | Set.member name justFloatedNow
                           && not (Map.findWithDefault False name appliedFloatSizes) -> do
                             modifyIORef' (gsFloatSizeApplied gs) (Map.insert name True)
                             pure cmds'
              _ -> pure cmds
          Just slot ->
            let (dx, dy, dw, dh) = dockSlotRectIn bandXs dockTopY dockBotY winW userS dl slot
                key = (round dx, round dy, round dw, round dh) :: (Int, Int, Int, Int)
                -- BOTTOM-DOCK FLOOR (owner 12-05, alpha 5; Envy r1 = bottom slots only): EVERY frame, so
                -- the engine re-reads the window's current x-span against the island (a resize across
                -- the island edge moves it both ways). The slot rect itself is still forced once.
                floorMark = if slot == DockBL || slot == DockBR then (AnchorBottomFloor :) else id
            in floorMark <$> if Map.lookup name appliedSlots == Just key
                 -- S3 (2026-11-04): no minimum size inside a slot, which owns the size; a minimum larger
                 -- than the quadrant would push the window past it. 'placeWindow' strips it on the forced
                 -- frame below, this on every other frame.
                 then filter (not . isMinSize) <$> c
                 else do
                   modifyIORef' (gsDockApplied gs) (Map.insert name key)
                   -- GUI-1/(2): a panel that is docked again must forget its pull-out size one-shot,
                   -- or the next pull-out would skip the re-apply.
                   if Map.member name appliedFloatSizes
                     then modifyIORef' (gsFloatSizeApplied gs) (Map.delete name)
                     else pure ()
                   applyDockIn bandXs dockTopY dockBotY winW userS dl name <$> c
      isMinSize (SetWindowMinSize _ _) = True
      isMinSize _ = False
      -- QUARTER DOCKING — restored 2026-09-14 (owner, voice 06:33 ET: "the chat
      -- panel should dock to the bottom-LEFT CORNER at partial height, but right
      -- now we can only dock the full vertical height").
      --
      -- A corner slot is a QUADRANT of the dock band, and 'applyDock' above is
      -- what draws it: SetWindowPosAlways + SetWindowSizeAlways for the slot's
      -- quarter rect — FORCED ONCE PER GEOMETRY CHANGE since 2026-09-19 (see the
      -- 'dock' binding above; re-forcing it every frame is what made a docked
      -- panel impossible to drag, resize or move into another panel).
      --
      -- ImGui's own dock tree CANNOT hold that quadrant.  A corner node needs a
      -- vertical split of an edge rail, and ImGui merges away a split whose other
      -- half holds no window — so a lone corner-docked panel sprang straight back
      -- to the full vertical edge.  Worse, a DOCKED window takes its pos and size
      -- from its node, so the quarter rect above was silently ignored the moment
      -- the panel entered a node.  b5c8ae1f ("Fix Ellie response tails and native
      -- panel placement") routed corner slots into DockBuilder and lost the
      -- quarter exactly there.
      --
      -- So a corner-dock request DETACHES the panel from any ImGui node (that is
      -- all FloatWindow does — DockBuilderDockWindow(title, 0) plus a cascade pos
      -- that applyDock overrides on this same frame) and hands the geometry back
      -- to the corner transform.  Native drag-docking onto the dockspace is
      -- untouched and still available to anyone who wants a real edge rail.
      --
      -- The DockWindow UICmd (opcode 55) and its engine handler were DELETED
      -- on 2026-09-14 by the corner-DRAG rung, which rebuilds the DLL anyway.
      -- Opcode 55 stays reserved in renderer_c_api.h so the wire numbering is
      -- stable.  FloatWindow (56) is the whole native placement surface now.
      --
      -- The same rung added the DRAG gesture for these slots: dragging a panel
      -- onto one of the engine's four gold corner wedges emits
      -- PanelDroppedOnCorner, which processUIEvents routes straight into
      -- 'dockNamedPanel' -- i.e. back into this same RequestPanelDock path.
      -- 2026-09-19 (dC, R93b) — THE PAYLOAD MUST BE THE WINDOW NAME, NOT THE PANEL
      -- NAME.  ImGui resolves window names by EXACT match, so a float built from the
      -- canonical name ("Friends") never finds the window this same panel opened
      -- ("Friends##hs") and the entire opcode-56 handler does nothing — silently.
      -- That is why the c3d5b676 undock route was invisible on screen.  The gate
      -- asserts the invariant for every dockable panel (panelSuite).
      placementCmd (RequestPanelDock panel _slot _useDefault) = FloatWindow (panelFloatWindowName panel)
      placementCmd (RequestPanelFloat panel) = FloatWindow (panelFloatWindowName panel)
  -- Publish the viewport size for event handlers, which never see PanelContext
  -- and need it to clamp cursor-spawned popups on-screen.
  writeIORef (gsWindowSize gs) (winW, winH)
  -- Forget the panels that LEFT their slot, so re-docking one forces its rect again
  -- instead of being silently skipped by the once-per-geometry rule above.
  let liveSlots = Set.fromList (Map.elems (dlSlots dl))
      -- GUI-6 fix: the chrome launch key is exempt (see staleForcedKeys); without that exemption
      -- it was deleted every frame and the Panels window was re-forced every frame.
      staleForced = staleForcedKeys liveSlots (Map.keys appliedSlots)
  unless (null staleForced) $
    modifyIORef' (gsDockApplied gs) (\m -> foldr Map.delete m staleForced)
  -- QUARTER DOCKING receipt (2026-09-14): one line per dock/float request with
  -- the quadrant it actually lands in, so "did I get a quarter or the whole
  -- edge?" is answerable from the log instead of from a screenshot.
  forM_ placementRequests $ \req -> do
    let px :: Float -> String
        px v = show (round v :: Int)
        line = case req of
          RequestPanelDock panel slot _ ->
            let (rx, ry, rw, rh) = dockSlotRectIn bandXs dockTopY dockBotY winW userS dl slot
            in "[Dock] " ++ T.unpack panel ++ " -> " ++ show slot
               ++ " rect=(" ++ px rx ++ "," ++ px ry ++ ","
               ++ px (rx + rw) ++ "," ++ px (ry + rh) ++ ")px"
          RequestPanelFloat panel ->
            "[Dock] " ++ T.unpack panel ++ " -> float window=\"" ++ T.unpack (panelFloatWindowName panel)
              ++ "\" rect=(free)"
    hPutStrLn stderr line
    hFlush stderr
    guiLogInfo gs line
  -- PIN class: PIN_RENDER. This publishes the exact UUID action table for the
  -- same cached command frame submitted below; no frame node changes lane.
  case pcInventory ctx of
    Just invState -> do
      panelOpen <- readIORef (gsPanelOpen gs)
      let needsInventoryActions =
            Map.findWithDefault False "Inventory" panelOpen
            || Map.findWithDefault False "RecentItems" panelOpen
      if needsInventoryActions
        then refreshInventoryActionFrame gs invState
        else do
          writeIORef (invActionFrame invState) emptyInventoryActionFrame
          writeIORef (invActionRejects invState) Set.empty
    Nothing -> pure ()
  -- Reserve the status-bar strip in the engine dockspace so left/right-docked
  -- panels start below the (toggleable) status bar. Send the status-bar HEIGHT
  -- at the live content scale when shown, 0 when hidden.
  setDockTopInset statusReserve
  -- Reserve the bottom toolbar's height too, so docked panels sit ABOVE it (mirror
  -- of the status-bar reserve). Use the same height as renderBottomBar.
  -- 2px LESS than the bar height: docked panels tuck slightly BEHIND the opaque
  -- bar so they always touch it — a 1px daylight sliver showed between docked
  -- panels and the bar at some scales (yeuph 2026-07-04).
  -- G2c: while the bar is hidden the reserve is its tab strip, so bottom-docked panels drop down.
  setDockBottomInset (if isOpen "Toolbar"
                        then (if toolbarCollapsed then toolbarTabHeight uiScale else stripHeight 23 uiScale) - 2
                        else 0)
  -- G2 (lane-GUI 12-13; owner: "the screen center needs to follow the center of vertical *and*
  -- horizontal docked panels"): the world rect = the central node minus the open corner-wedge
  -- panels' columns; both lens shifts come from its centre (Viewer.GUI.ViewRect, one formula) and are
  -- pushed to the engine, where the render projection, the frustum and the click ray read them.
  -- PIN_RENDER (this function's thread); the maths is FREE.
  let wedgeRects = [ (slot == DockTL || slot == DockBL, dockSlotRectIn bandXs dockTopY dockBotY winW userS dl slot)
                   | (slot, name) <- Map.toList (dlSlots dl), isOpen name ]
      (wedgeL, wedgeR) = wedgeEdges wedgeRects
      (lensSX, lensSY) = lensShiftsFor winW winH (viewRectFor winW winH central wedgeL wedgeR)
  setLensShift lensSX lensSY
  cmds <- sequence
    [ if isOpen "MenuBar" then renderMenuBar gs ctx panels else pure []
    -- Backlog (c) (2026-12-08): the launch placement is FirstUseEver and never re-forced on a band
    -- change, so a startup-open Panels waits for the work-area top (K2b) as Ellie does; outside
    -- panelsChromeDock, so a held build emits nothing and leaves the memo absent.
    , if isOpen "Panels" then
        deferUntilWorkTop "PANELS" (gsPanelsPlaceDeferred gs) workAreaTopPx $ do
          engVis <- rendererGetEnginePanelVisible
          panelsChromeDock gs winW userS dockTopY dockBotY appliedSlots
            (renderPanelControl panels (engVis /= 0))
      else pure []
    , if isOpen "Console" then dock "Console" (renderConsole gs) else pure []
    , if isOpen "Chat"    then dock "Chat" (renderChat gs)       else pure []
    -- Backlog (a) (2026-12-08): Ellie's first-use spot is the band centre, so a startup-open Ellie
    -- waits for the work-area top as Advanced Graphics does (K2b); outside 'dock', so a held build
    -- emits nothing at all.
    , if isOpen "Ellie"
        then deferUntilWorkTop "ELLIE" (gsElliePlaceDeferred gs) workAreaTopPx
               (dock "Ellie" (renderElliePanel uiScale (winW, dockTopY, dockBotY - dockTopY) (gsEllie gs)))
        else pure []
    , if isOpen "Friends" then dock "Friends" (renderFriends gs) else pure []
    , if isOpen "Nearby"  then dock "Nearby" (renderNearby gs)   else pure []
    , if isOpen "AreaSearch" then case pcAreaSearch ctx of
        Just as -> do
          objNames <- readIORef (gsObjectNames gs)
          dock "AreaSearch" (renderAreaSearch as (pcSceneObjects ctx) (pcCamPos ctx) objNames)
        Nothing -> pure []
      else pure []
    , if isOpen "Perf" then dock "Perf" (renderPerfPanel gs ctx) else pure []
    , if isOpen "Derender" then dock "Derender" (renderDerender gs) else pure []
    , if isOpen "Network" then dock "Network" (pure (renderNetwork (findSlotForPanel dl "Network") ctx)) else pure []
    , if isOpen "IM" then do
        -- The pop-outs behind it are windows of their own: a corner slot places the Messages window alone.
        (messages, popOuts) <- break (== EndWindow) <$> renderIM gs
        (++ popOuts) <$> dock "IM" (pure messages)
      else renderPopOuts gs   -- [POPOUT-STAYS]
    , if isOpen "Minimap" then dock "Minimap" (renderMinimap gs ctx) else pure []
    , if isOpen "Groups" then dock "Groups" (renderGroups gs) else pure []
    , if isOpen "Inventory" then case pcInventory ctx of
        Just invState -> dock "Inventory" (renderInventory gs invState winW winH)
        Nothing -> pure []
      else pure []
    , renderInspector gs ctx
    , renderProfile gs
    , renderGroupProfile gs
    , renderGroupJoin gs
    , renderDebitAsk gs
    , renderSendNotice gs
    , renderContextMenu gs
    -- bug-mesh-highlight-v2-cleanup (2026-05-16): yeuph 13:59Z visual debris
    -- removal. The bug-mesh-highlight-v2 outline (gold edge from composite
    -- shader edge-detect against meshHashTex) is now the SOLE on-screen
    -- hover indicator. renderAnnotationHoverOutline drew a blue bounding
    -- box (4 DrawRectFilled at top/bottom/left/right of bbox) + a 36-segment
    -- blue circle inscribed in the bbox - both cursor-following. yeuph's
    -- v1-UI-polish-batch on 2026-05-14 already removed it once; the
    -- bug-mesh-highlight-untextured branch (the base for v2) never absorbed
    -- that removal, so v2-cleanup re-applies it. Removal of the call also
    -- eliminates the "red box" yeuph perceived (likely the bbox edges in
    -- contrast with backdrop) since the function no longer draws ANY UICmd.
    , renderAnnotationPanel gs
    , renderScriptDialog gs
    , renderLoadURLPrompt gs
    , renderScriptTpPrompt gs
    , renderPayDialog gs
    , renderNotificationModal gs
    , renderToasts gs winW winH
    , renderAboutDialog gs
    , renderCommandsDialog gs
    , CameraGuide.renderCameraGuide gs   -- [CAMGUIDE]
    , if isOpen "EventSearch" then do
        searchCmds <- renderEventSearch (gsEventSearch gs)
        detailCmds <- renderEventDetail (gsEventSearch gs)
        return (applyDockIn bandXs dockTopY dockBotY winW userS dl "EventSearch" (searchCmds ++ detailCmds))
      else pure []
    , if isOpen "PeopleSearch" then dock "PeopleSearch" (renderPeoplePanel gs ctx) else pure []
    , if isOpen "PlacesSearch" then dock "PlacesSearch" (renderPlacesSearch (gsPlacesSearch gs)) else pure []
    , if isOpen "GroupSearch" then dock "GroupSearch" (renderGroupSearch (gsGroupSearchSt gs)) else pure []
    , if isOpen "Search" then dock "Search" (renderUnifiedSearch gs) else pure []
    , if isOpen "WorldMap" then dock "WorldMap" (renderWorldMap gs ctx) else pure []
    , if isOpen "Preferences" then dock "Preferences" (renderPreferences gs) else pure []
    -- #7 (2026-09-12): centered Preferences overlay (Ctrl+P), independent of the
    -- docked panel above; rendered outside the corner-dock transform.
    , do prefsCentered <- readIORef (gsPrefsCenteredOpen gs)
         if prefsCentered then renderPreferencesCentered gs winW winH else pure []
    , if isOpen "Environment" then dock "Environment" (renderEnvironmentPanel gs) else pure []
    , if isOpen "Landmarks" then dock "Landmarks" (renderLandmarks gs ctx) else pure []
    -- "Upload a model": its size comes from the room between the bars (UploadWindow.placesOf), its work runs in PanelSubmit.
    , if isOpen "MeshUpload"
        then renderUploadPanel (gsUploadPanel gs) (Upload.Frame userS 0 (fst barBand) winW (snd barBand - fst barBand))
        else pure []
    , if statusVisible then renderStatusBar gs ctx else pure []
    , if isOpen "MuteList" then dock "MuteList" (renderMuteList gs) else pure []
    , if isOpen "Notifications" then dock "Notifications" (renderNotifications gs) else pure []
    , if isOpen "Worn" then case pcInventory ctx of
        Just invState -> dock "Worn" (renderWorn gs invState)
        Nothing -> pure []
      else pure []
    , if isOpen "Outfits" then case pcInventory ctx of
        Just invState -> dock "Outfits" (renderOutfits gs invState)
        Nothing -> pure []
      else pure []
    , if isOpen "RecentItems" then case pcInventory ctx of
        Just invState -> dock "RecentItems" (renderRecentItems invState)
        Nothing -> pure []
      else pure []
    , if isOpen "AboutLand" then dock "AboutLand" (renderAboutLand gs (pcWinHeight ctx)) else pure []
    , if isOpen "RegionInfo" then dock "RegionInfo" (renderRegionInfo gs ctx) else pure []
    , if isOpen "QuickSearch" then dock "QuickSearch" (renderUniversalSearch gs) else pure []
    , if isOpen "DockManager" then renderDockManager gs else pure []
    , if isOpen "Emoji" then pure (scaleDeclaredSizes (uiScale / 1.5) (renderEmojiPicker gs)) else pure []
    , if isOpen "QuickActions" then pure (scaleDeclaredSizes (uiScale / 1.5) (renderQuickActions gs)) else pure []
    -- #5 (2026-09-12): Escape game menu + its log-out confirm. GameMenu open-state
    -- lives in the manifest panel map (id 2029); the confirm is an independent
    -- IORef so it never docks.
    , if isOpen "GameMenu" then pure (renderGameMenu winW winH) else pure []
    -- 2026-09-13: the "Camera" panel (opened by the Camera button in Graphics; Esc closes).
    -- 2026-09-13: "Ellie Controls" (opened by the Esc menu's Ellie entry; Esc closes).
    , if isOpen "EllieControls" then renderEllieControlsPanel (gsEllie gs) uiScale winW winH else pure []
    , if isOpen "Camera" then renderCameraPanel gs winW winH else pure []
    -- 2026-09-13: the "Avatars" panel (opened by the Avatars button in Graphics; Esc closes).
    , if isOpen "Avatars" then renderAvatarsPanel gs winW winH else pure []
    -- 2026-09-13 REWORK: the "Collision Camera" panel (Collision Camera button in
    -- Graphics; Esc closes).
    , if isOpen "CollisionCamera" then renderCollisionCameraPanel gs winW winH else pure []
    -- 2026-09-14: "Advanced Graphics" (Advanced Graphics button in Graphics; Esc closes).
    , if isOpen "AdvancedGraphics"
        then deferUntilWorkTop "ADVGFX" (gsAdvGfxPlaceDeferred gs) workAreaTopPx (renderAdvancedGraphicsPanel gs winW winH dockTopY dockBotY)
        else pure []
    , do logoutConfirm <- readIORef (gsLogoutConfirmOpen gs)
         pure (if logoutConfirm then renderLogoutConfirm winW winH else [])
    -- New agent panels
    , if isOpen "Voice" then dock "Voice" (renderVoicePanel (gsVoiceUI gs)) else pure []
    , if isOpen "BabyGrid" then dock "BabyGrid" (do s <- readIORef (gsBabyGridStats gs); renderBabyGridPanel s) else pure []
    , if isOpen "GroupChat" then dock "GroupChat" (numberLinks gs =<< renderGroupChatPanel (renderTextWithURLs . replaceEmoji) gs) else pure []
    , if isOpen "Music" then dock "Music" (renderMusicPlayer gs) else pure []
    , if isOpen "DJ" then dock "DJ" (renderDJPanel gs ctx) else pure []
    , Broadcast.renderBroadcastBadge (gsBroadcast gs) (isOpen "DJ") (uiScale / 1.5) winW winH dockTopY
    , if isOpen "BuildTools" then dock "BuildTools" (renderBuildTools (gsBuildState gs) gs) else pure []
    , if isOpen "LandTools" then dock "LandTools" (renderLandTools (gsBuildState gs) gs) else pure []
    , renderChatOverlay gs winW winH
    , case pcInventory ctx of
        Just invState -> renderGivePicker gs invState
        Nothing -> pure []
    , if isOpen "Toolbar" then renderBottomBar gs panels ctx else pure []
    , renderRestartWarning gs userS winW dockTopY
    , renderRecBadge userS winW dockTopY
    ]
  return (map placementCmd placementRequests ++ concat cmds)

-- | Right-click on the status-bar SND/MUS buttons toggles the Preferences panel:
-- opens it to the Audio tab (via the gsPrefsForceAudio one-shot) when it's
-- closed, and closes it when it's already open (so a second right-click dismisses).
toggleAudioPrefs :: GUIState -> IO ()
toggleAudioPrefs gs = do
  panels <- readIORef (gsPanelOpen gs)
  if Map.findWithDefault False "Preferences" panels
    then modifyIORef' (gsPanelOpen gs) (Map.insert "Preferences" False)
    else do
      modifyIORef' (gsPanelOpen gs) (Map.insert "Preferences" True)
      writeIORef (gsPrefsForceAudio gs) True

-- | Process UI events related to panel toggling.
processUIEvents :: GUIState -> [UIEvent] -> IO ()
processUIEvents gs events = mapM_ (Broadcast.handleBroadcastEvent (gsBroadcast gs) (gsPanelOpen gs)) events
  >> mapM_ (\e -> PMF.parcelMediaFormEvent e >>= \mine -> unless mine (uploadEvent e >>= \ours -> unless ours (handleEvent e))) events
  where
    -- "Upload a model" (14000-14099). Before 'handleEvent', whose CheckboxToggled equation would take the rights box.
    uploadEvent = uploadPanelEvent uploadAsk (gsUploadPanel gs)
    uploadAsk ask = case ask of
      Upload.WantFile      -> splashWorldWindow >>= chooseFile (gsUploadPanel gs)
      Upload.WantItem _    -> openPanel "Inventory"
      Upload.WantInventory -> openPanel "Inventory"
      -- Not in this version: with 'NoUploadYet' the window asks for neither. The part that talks to Second Life takes these two.
      Upload.WantPrice     -> pure ()
      Upload.WantUpload _  -> pure ()
    openPanel name = modifyIORef' (gsPanelOpen gs) (Map.insert name True)
    -- COLLISION CAMERA (2026-09-13 rework): 6140 opens the panel; 6141-6150 are
    -- its controls and fold into camWallKnobsRef. The debounced writer persists
    -- them to viewer_config.json "camera" (CameraWall.cameraWallConfigTick).
    cameraWallEvent e = do
      old <- readIORef (camWallKnobsRef gs)
      let new = handleCameraWallEvent e old
      when (new /= old) $ do
        -- 2026-09-13: the owner's ALL TEST config had the collision camera OFF
        -- and nobody could say who turned it off. Every flip is now in the run log.
        when (cwEnabled new /= cwEnabled old) $
          putStrLn ("[CAMWALL] enabled -> " ++ show (cwEnabled new) ++ " (panel event " ++ show e ++ ")")
        writeIORef (camWallKnobsRef gs) new
        getCurrentTime >>= writeIORef (camWallConfigDirtyRef gs) . Just
    -- ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner): 6160 opens the panel; 6161-6163
    -- are its controls and fold into gfxKnobsRef. Every change is pushed to the engine
    -- IMMEDIATELY (so the owner sees the shadows change while dragging) and persisted by
    -- the debounced writer to viewer_config.json "graphics" (GraphicsPrefs.graphicsConfigTick).
    -- The Shadow Quality slider inside the same panel keeps its own handler (19044).
    graphicsPrefEvent e = do
      old <- readIORef (gfxKnobsRef gs)
      let new = handleGraphicsPrefEvent e old
      when (new /= old) $ do
        writeIORef (gfxKnobsRef gs) new
        applyGraphicsKnobs new
        getCurrentTime >>= writeIORef (gfxConfigDirtyRef gs) . Just
    -- [CAMGUIDE] Help > Camera guide (7409), its Close (7410) and X (2111), its Show at launch
    -- tickbox (7411). First, so the CheckboxToggled catch-all further down never takes 7411.
    handleEvent (MenuItemClicked 7409) = CameraGuide.openCameraGuide gs
    handleEvent (ButtonClicked 7410) = CameraGuide.closeCameraGuide gs
    handleEvent (ButtonClicked 2111) = CameraGuide.closeCameraGuide gs
    handleEvent (CheckboxToggled 7411 v) = CameraGuide.setCameraGuideShow gs v
    handleEvent (ButtonClicked 6140) = guiTogglePanel gs "CollisionCamera"
    handleEvent e@(CheckboxToggled eid _)
      | eid >= 6141 && eid <= 6150 = cameraWallEvent e
    handleEvent e@(SliderChanged eid _)
      | eid >= 6141 && eid <= 6150 = cameraWallEvent e
    handleEvent e@(ButtonClicked eid)
      | eid >= 6141 && eid <= 6150 = cameraWallEvent e
    handleEvent (ButtonClicked 6160) = guiTogglePanel gs "AdvancedGraphics"
    handleEvent e@(SliderChanged eid _)
      | eid >= 6161 && eid <= 6163 = graphicsPrefEvent e
    handleEvent e@(ButtonClicked eid)
      | eid >= 6161 && eid <= 6163 = graphicsPrefEvent e
    -- MESH DETAIL (lane M M8, 2026-10-02): the decimator tier combo in the same panel.
    handleEvent e@(ComboSelected 6164 _) = graphicsPrefEvent e
    -- PIN_RENDER: apply live on the HWND owner; only persist a successful switch.
    handleEvent (CheckboxToggled 19046 windowed) = do
      -- WINDOW RECT (backlog d): keep the windowed rect the user leaves for fullscreen.
      unless windowed $ splashWorldWindow >>= saveWorldWindowRect "to-fullscreen"
      changed <- rendererSetWindowed (if windowed then 1 else 0)
      actual <- (/= 0) <$> rendererIsWindowed
      writeIORef (gsWindowedMode gs) actual
      splashSetWindowed actual   -- owner 09-27: the teleport loading screen follows the window mode
      if changed /= 0
        then do
          saveWindowedMode actual
          guiLogInfo gs $ if actual
            then "[Graphics] Windowed mode enabled; reduces performance (lower FPS)"
            else "[Graphics] Fullscreen mode enabled"
        else guiLogInfo gs "[Graphics] Could not change window mode; preference was not saved"
    handleEvent (CheckboxToggled eid _val) = do
      -- 2028 was an emitted-id predecessor for QuickSearch.  No current widget
      -- emits it, but retaining the read-side alias preserves old queued input.
      let panelName = if eid == 2028
            then Just "QuickSearch"
            else panelNameFromToggleId eid
      case panelName of
        Just "ChatOverlay" -> modifyIORef' (gsChatOverlay gs) not
        Just name -> guiTogglePanel gs name
        Nothing   -> case eid of
          19010 -> modifyIORef' (gsWorldSoundMuted gs) not
          19011 -> modifyIORef' (gsParcelMusicMuted gs) not
          23050 -> modifyIORef' (djAnnounceOptIn (gsDJ gs)) not  -- DJ announce opt-in
          23051 -> modifyIORef' (djAnnounceShout (gsDJ gs)) not  -- DJ announce say/shout
          -- On Air: local now-playing chat line. Default ON, so this checkbox is
          -- the opt-OUT. Written through immediately — a preference the user
          -- turns off must not come back because the session ended badly.
          23055 -> do
            modifyIORef' (djChatNotify (gsDJ gs)) not
            savePreferences gs "preferences.txt"
          19024 -> modifyIORef' (gsShowTimestamps gs) not
          19026 -> readIORef (gsBusyMode gs) >>= guiSetBusyMode gs . not
          19027 -> modifyIORef' (gsAwayMode gs) not
          19040 -> modifyIORef' (gsChatLogEnabled gs) not
          19041 -> modifyIORef' (gsAutoDeclineObjects gs) not
          19042 -> modifyIORef' (gsAutoDeclineGroupInvites gs) not
          19080 -> modifyIORef' (gsChatOverlay gs) not
          19068 -> modifyIORef' (gsShowNameTags gs) not  -- #8 in-world name tags
          19069 -> modifyIORef' (gsFaceCameraStanding gs) not  -- face the camera while standing (owner 2026-09-24)
          -- Avatars panel: hide name tags behind geometry (2026-09-13). Routed here
          -- rather than as its own equation because THIS equation is a catch-all for
          -- CheckboxToggled and would shadow any later one.
          6136 -> applyAvatarPref (CheckboxToggled eid False)
          19034 -> do  -- SSAO toggle
            modifyIORef' (gsSSAOEnabled gs) not
            v <- readIORef (gsSSAOEnabled gs)
            rendererSetSSAOEnabled (if v then 1 else 0)
          19036 -> pure ()  -- RT Shadows: pipeline not built yet, ignore
          19037 -> pure ()  -- RT Reflections: pipeline not built yet, ignore
          19038 -> pure ()  -- FSR Upscale: pipeline not ready, ignore
          19090 -> writeIORef (gsSkyPreset gs) 0  -- Auto (server-driven)
          19091 -> writeIORef (gsSkyPreset gs) 1  -- Sunrise
          19092 -> writeIORef (gsSkyPreset gs) 2  -- Midday
          19093 -> writeIORef (gsSkyPreset gs) 3  -- Sunset
          19094 -> writeIORef (gsSkyPreset gs) 4  -- Midnight
          -- GUI-6 (2026-09-20, dC): the engine's "Engine" stats window.  ImGui reports the
          -- NEW value (renderer_c_api.cpp UI_CHECKBOX), so it is written through unflipped.
          19250 -> rendererSetEnginePanelVisible (if _val then 1 else 0)
          _ -> pure ()
    handleEvent (SliderChanged 6001 val) =
      writeIORef (gsDrawDistance gs) val
    -- Live avatar-budget slider (2026-07-25, yeuph UX spec): UI scale is monotonic —
    -- 0 = ALL avatars cheap, 1-99 = nearest N full, 100 = unlimited (mapped to the
    -- internal sentinel). Takes effect next frame via the per-frame readAvBudgetN.
    -- 2026-07-26 (yeuph): PERSIST ON CHANGE. preferences.txt was written only on a clean
    -- shutdown / explicit Save Now, so every force-kill, crash or freeze silently threw
    -- away the slider position and the next launch restored a STALE one -- the mechanism
    -- behind "it keeps starting at partial avatar detail". Write-through on each effective
    -- change makes the position survive any exit. Guarded on an actual change (a drag
    -- fires this handler every frame at the same rounded value), so a drag writes the
    -- 600-byte file once per integer step, not once per frame.
    handleEvent (SliderChanged 6002 val) = do
      let v = round val
          n = if v >= 100 then AvBudget.avBudgetUnlimitedN else v
      old <- AvBudget.readAvBudgetN
      when (n /= old) $ do
        AvBudget.setAvBudgetNUser n
        savePreferences gs "preferences.txt"
    -- Third-person camera defaults (6120 "Camera" button opens the Camera panel,
    -- 6121-6124 sliders, 6125 reset). Handled here alongside the sibling graphics
    -- sliders 6001/6002.
    -- These only mutate gsCamDefaults + persist; the render loop reads the offsets
    -- each frame and applies an angle/distance change to the live camera once (see
    -- gsCamDefApplied). Persist on any effective change so the position survives a
    -- force-kill / crash (same rule as the avatar-budget slider above).
    handleEvent ev@(SliderChanged wid _)
      | wid >= 6121 && wid <= 6124 = applyCamDefault ev
    handleEvent (ButtonClicked 6120)        = guiTogglePanel gs "Camera"
    handleEvent ev@(ButtonClicked 6125)     = applyCamDefault ev
    -- Avatars panel (2026-09-13). 6130 opens it; 6131-6135 are the five name-tag size
    -- steps, 6136 the occlusion checkbox, 6137 the tag-distance slider. Slider 6002 and
    -- checkbox 19068 also live in that window now but keep their ORIGINAL handlers
    -- (above / in the CheckboxToggled branch) -- they were moved, not reimplemented.
    handleEvent (ButtonClicked 6130)        = guiTogglePanel gs "Avatars"
    handleEvent ev@(ButtonClicked wid)
      | wid >= 6131 && wid <= 6135 = applyAvatarPref ev
    handleEvent ev@(SliderChanged 6137 _)   = applyAvatarPref ev
    -- NAMED-3: drag the landmarks splitter (replaces the old ^/v buttons). delta is
    -- MouseDelta.y px; /400 matches the splitRatio*400 top-child height for 1:1 drag feel.
    -- Owner 09-27: Profile About pane height (splitter under the pane): drag down = taller.
    handleEvent (SplitterDragged 16260 delta) =
      modifyIORef' (gsProfileAboutH gs) (\h -> max 80 (min 1200 (h + delta)))
    -- G4 (owner 12-13): the Search list | detail bar (drag right = a wider list) and the People
    -- panel's kit bar (list width in scale-1 px; the engine sends delta already divided by the scale).
    handleEvent (SplitterDragged sid delta)
      | sid == searchSplitterId = modifyIORef' (gsSearchDetailW gs) (searchDetailDrag delta)
      | sid == peopleSplitterId = modifyIORef' (gsPeopleDetailW gs) (peopleDetailDrag delta)
    -- G2c: hide the bottom bar to its tab / bring it back.
    handleEvent (ButtonClicked 7061) = writeIORef (gsToolbarCollapsed gs) True
    handleEvent (ButtonClicked 7062) = writeIORef (gsToolbarCollapsed gs) False
    handleEvent (SplitterDragged 16250 delta) =
      modifyIORef' (gsLandmarksSplit gs) (\r -> max 80 (min 1200 (r - delta)))  -- tpReserve px: drag DOWN shrinks TP to the 80px static reveal (clamped, can't go below), drag UP grows TP / collapses Saved Locations to its header
    handleEvent (ButtonClicked 7001) = writeIORef (gsConsoleFilter gs) LogNormal
    handleEvent (ButtonClicked 7002) = writeIORef (gsConsoleFilter gs) LogInfo
    handleEvent (ButtonClicked 7003) = writeIORef (gsConsoleFilter gs) LogWarning
    handleEvent (ButtonClicked 7004) = writeIORef (gsConsoleFilter gs) LogError
    handleEvent (ButtonClicked 7005) = writeIORef (gsConsoleLog gs) Seq.empty
    handleEvent (ButtonClicked 7006) = writeIORef (gsChatMessages gs) Seq.empty
    -- Copy console to clipboard
    handleEvent (ButtonClicked 7050) = do
      entries <- readIORef (gsConsoleLog gs)
      minLevel <- readIORef (gsConsoleFilter gs)
      let msgs = filter (\e -> leLevel e >= minLevel) (toList entries)
          text = unlines [T.unpack (leMessage e) | e <- msgs]
      _ <- setClipboardText text
      guiLogInfo gs $ "[Console] Copied " ++ show (length msgs) ++ " entries to clipboard"
    -- Copy chat to clipboard
    handleEvent (ButtonClicked 7051) = do
      messages <- readIORef (gsChatMessages gs)
      let msgs = toList messages
          text = unlines ["[" ++ T.unpack (cmTime cm) ++ "] "
                         ++ T.unpack (cmFrom cm) ++ ": "
                         ++ T.unpack (cmMessage cm) | cm <- msgs]
      _ <- setClipboardText text
      guiLogInfo gs $ "[Chat] Copied " ++ show (length msgs) ++ " messages to clipboard"
    -- Chat scroll lock toggle
    handleEvent (ButtonClicked 7049) = do
      locked <- readIORef (gsChatScrollLock gs)
      if locked
        then do
          -- Unlock: jump to bottom
          writeIORef (gsChatScrollLock gs) False
          writeIORef (gsChatNewSinceLock gs) 0
          writeIORef (gsChatScrollBottom gs) True
        else writeIORef (gsChatScrollLock gs) True
    -- Menu bar View items
    handleEvent (MenuItemClicked 7101) = guiTogglePanel gs "Chat"
    handleEvent (MenuItemClicked 7102) = guiTogglePanel gs "Friends"
    handleEvent (MenuItemClicked 7103) = guiTogglePanel gs "Nearby"
    handleEvent (MenuItemClicked 7104) = guiTogglePanel gs "IM"
    handleEvent (MenuItemClicked 7105) = guiTogglePanel gs "Groups"
    handleEvent (MenuItemClicked 7106) = guiTogglePanel gs "Inventory"
    handleEvent (MenuItemClicked 7107) = guiTogglePanel gs "Minimap"
    handleEvent (MenuItemClicked 7108) = guiTogglePanel gs "AreaSearch"
    handleEvent (MenuItemClicked 7109) = guiTogglePanel gs "Console"
    handleEvent (MenuItemClicked 7110) = guiTogglePanel gs "Perf"
    handleEvent (MenuItemClicked 7111) = guiTogglePanel gs "Network"
    handleEvent (MenuItemClicked 7112) = guiTogglePanel gs "Derender"
    handleEvent (MenuItemClicked 7113) = guiTogglePanel gs "StatsBar"
    handleEvent (MenuItemClicked 7138) = guiTogglePanel gs "Panels"
    handleEvent (MenuItemClicked 7139) = guiTogglePanel gs "DJ"
    handleEvent (MenuItemClicked 7141) = guiTogglePanel gs "Toolbar"
    handleEvent (MenuItemClicked 7118) = guiTogglePanel gs "Preferences"
    handleEvent (MenuItemClicked 7119) = guiTogglePanel gs "MuteList"
    handleEvent (MenuItemClicked 7120) = guiTogglePanel gs "Worn"
    handleEvent (MenuItemClicked 7125) = guiTogglePanel gs "Outfits"
    handleEvent (MenuItemClicked 7126) = guiTogglePanel gs "RegionInfo"
    handleEvent (MenuItemClicked 7121) = guiTogglePanel gs "RecentItems"
    handleEvent (MenuItemClicked 7127) = guiTogglePanel gs "QuickActions"
    handleEvent (MenuItemClicked 7128) = modifyIORef' (gsChatOverlay gs) not
    -- New agent panels
    handleEvent (MenuItemClicked 7130) = guiTogglePanel gs "Voice"
    handleEvent (MenuItemClicked 7131) = guiTogglePanel gs "BabyGrid"
    handleEvent (MenuItemClicked 7132) = guiTogglePanel gs "GroupChat"
    handleEvent (MenuItemClicked 7133) = guiTogglePanel gs "BuildTools"
    handleEvent (MenuItemClicked 7134) = guiTogglePanel gs "LandTools"
    handleEvent (MenuItemClicked 7135) = guiTogglePanel gs "AvatarEditor"
    handleEvent (MenuItemClicked 7136) = guiTogglePanel gs "Music"
    handleEvent (MenuItemClicked 7137) = guiTogglePanel gs "RLV"  -- M3: RLV at 7137 (WidgetIds.menuRLV); 7136 was shadowed by Music above
    -- [INVSEARCH] Live filter boxes (Viewer.GUI.FilterBox): TextChanged comes on every edit and the
    -- filter is what the box shows now (its own engine buffer). PIN_RENDER (UI dispatch).
    -- Chat search text
    handleEvent (TextChanged 3008) = readFilterBox 3008 >>= writeIORef (gsChatSearch gs)
    -- Console search text (3009 — distinct from TP history 3006)
    handleEvent (TextChanged 3009) = readFilterBox 3009 >>= writeIORef (gsConsoleSearch gs)
    -- IM message search text
    handleEvent (TextChanged 8600) = readFilterBox 8600 >>= writeIORef (gsIMSearch gs)
    -- TP history search text
    handleEvent (TextChanged 3006) = readFilterBox 3006 >>= writeIORef (gsTPHistSearch gs)
    -- Universal search text
    handleEvent (TextChanged 22000) = readFilterBox 22000 >>= writeIORef (gsUniversalSearch gs)
    -- [IMPORT] Preferences > Privacy: offer the import again. The window itself lives at the login
    -- screen (nothing of a live session is rewritten under it), so this only clears the marker.
    handleEvent (ButtonClicked 19150) = do
      clearImportSeen "."
      guiAddChat gs "[Import]" "The \"bring over from another viewer\" window will be offered at the login screen the next time OpenGirl starts." 0
    -- Clear TP history
    handleEvent (ButtonClicked 10500) =
      writeIORef (gsTeleportHistory gs) Seq.empty
    -- Clear notification history
    handleEvent (ButtonClicked 10700) =
      writeIORef (gsNotifyHistory gs) Seq.empty
    -- Clear recent items (handled in OpenGirl.hs where InventoryState is accessible)
    handleEvent (ButtonClicked 10800) = pure ()
    -- Preferences: chat filter buttons
    handleEvent (ButtonClicked 19020) = writeIORef (gsChatFilter gs) 0
    handleEvent (ButtonClicked 19021) = writeIORef (gsChatFilter gs) 1
    handleEvent (ButtonClicked 19022) = writeIORef (gsChatFilter gs) 2
    handleEvent (ButtonClicked 19023) = writeIORef (gsChatFilter gs) 3
    -- Sky/time-of-day presets (Environment panel + Preferences>Graphics). These
    -- are rendered as Buttons (-> ButtonClicked); the pre-existing 19090-19094
    -- handlers only lived under CheckboxToggled, so the presets never actually
    -- fired. Wire them here so the day/night-cycle scrub works (yeuph 2026-07-04).
    handleEvent (ButtonClicked 19090) = writeIORef (gsSkyPreset gs) 0
    handleEvent (ButtonClicked 19091) = writeIORef (gsSkyPreset gs) 1
    handleEvent (ButtonClicked 19092) = writeIORef (gsSkyPreset gs) 2
    handleEvent (ButtonClicked 19093) = writeIORef (gsSkyPreset gs) 3
    handleEvent (ButtonClicked 19094) = writeIORef (gsSkyPreset gs) 4
    -- MAT S3 "Sharp material maps" Auto / On / Off: live at once (the next decodes and
    -- re-fit passes) and written through on the click (the avatar-slider rule).
    handleEvent (ButtonClicked 19190) =
      writeIORef (gsSharpMaps gs) 0 >> setMapSharpSetting MapSharpAuto >> savePreferences gs "preferences.txt"
    handleEvent (ButtonClicked 19191) =
      writeIORef (gsSharpMaps gs) 1 >> setMapSharpSetting MapSharpOn >> savePreferences gs "preferences.txt"
    handleEvent (ButtonClicked 19192) =
      writeIORef (gsSharpMaps gs) 2 >> setMapSharpSetting MapSharpOff >> savePreferences gs "preferences.txt"
    handleEvent (SliderChanged 19025 val) =
      writeIORef (gsToastDuration gs) val
    handleEvent (SliderChanged 19050 val) =
      writeIORef (gsChatFontScale gs) val
    handleEvent (SliderChanged 19060 val) =
      writeIORef (gsMaxBandwidth gs) (round val)
    handleEvent (SliderChanged 19043 val) =
      writeIORef (gsAutoAfkMinutes gs) (round val)
    handleEvent (SliderChanged 19081 val) =
      writeIORef (gsChatOverlayLines gs) (max 3 (min 20 (round val)))
    -- Audio volume sliders (applied to the audio worker in UIEventDispatch /
    -- CallbackWiring, which hold the worker handle). Here we just persist state.
    handleEvent (SliderChanged 19130 val) =
      writeIORef (gsMasterVolume gs) (max 0 (min 1 val))
    handleEvent (SliderChanged 19131 val) =
      writeIORef (gsMusicVolume gs) (max 0 (min 1 val))
    handleEvent (SliderChanged 19132 val) =
      writeIORef (gsSfxVolume gs) (max 0 (min 1 val))
    -- Preferences: Save Now
    handleEvent (ButtonClicked 19071) = do
      savePreferences gs "preferences.txt"
      guiLogInfo gs "[Preferences] Saved to disk"
    -- Preferences: Reset to Defaults
    handleEvent (ButtonClicked 19070) = do
      writeIORef (gsDrawDistance gs) 32
      writeIORef (gsWorldSoundMuted gs) soundMutedByDefault
      writeIORef (gsParcelMusicMuted gs) soundMutedByDefault
      writeIORef (gsShowTimestamps gs) True
      guiSetBusyMode gs False
      writeIORef (gsAwayMode gs) False
      writeIORef (gsToastDuration gs) 8.0
      writeIORef (gsChatLogEnabled gs) True
      writeIORef (gsAutoDeclineObjects gs) False
      writeIORef (gsAutoDeclineGroupInvites gs) False
      writeIORef (gsFaceCameraStanding gs) False
      writeIORef (gsChatFontScale gs) 1.0
      writeIORef (gsMaxBandwidth gs) 1500
      writeIORef (gsAutoAfkMinutes gs) 0
      writeIORef (gsChatFilter gs) 0
      writeIORef (gsChatOverlay gs) False
      writeIORef (gsChatOverlayLines gs) 8
      writeIORef (gsMasterVolume gs) 1.0
      writeIORef (gsMusicVolume gs) 0.5
      writeIORef (gsSfxVolume gs) 0.8
      writeIORef (gsSharpMaps gs) 0; setMapSharpSetting MapSharpAuto  -- MAT S3: Auto
      writeIORef (gsSSAOEnabled gs) True; rendererSetSSAOEnabled 1
      writeIORef (gsSSAOQuality gs) 1; rendererSetSSAOQuality 1
      writeIORef (gsWaterQuality gs) 1; rendererSetWaterQuality 1  -- Standard
      -- Shadow default is Medium (2048) -- the pre-slider behaviour.
      writeIORef (gsShadowQuality gs) 1; rendererSetShadowQuality (shadowTierTexels 1)
      writeIORef (gsRTShadowsEnabled gs) False; rendererSetRTShadowsEnabled 0
      writeIORef (gsRTReflectionsEnabled gs) False; rendererSetRTReflectionsEnabled 0
      writeIORef (gsUpscaleEnabled gs) False; rendererSetUpscaleEnabled 0
      writeIORef (gsUpscaleSharpness gs) 0.5; rendererSetUpscaleSharpness 0.5
      writeIORef (gsRenderResolution gs) RenderNative; rendererSetRenderResolution 0
      handleEvent (CheckboxToggled 19046 False)
      -- 2026-07-26 (yeuph): Full-Detail Avatars belongs in Reset-to-Defaults, and its
      -- default is UNLIMITED (slider 100). Without this the reset left whatever partial
      -- budget was in effect, so "reset to defaults" could not get you back to full detail.
      AvBudget.setAvBudgetNUser AvBudget.avBudgetUnlimitedN
      guiLogInfo gs "[Preferences] Reset all to defaults"
    -- M80 declarative combo: persisted immediately and applied through the
    -- renderer's existing render-thread recreation boundary.
    handleEvent (ComboSelected 19045 idx) = do
      let selected = renderResolutionFromIndex idx
      previous <- readIORef (gsRenderResolution gs)
      when (selected /= previous) $ do
        writeIORef (gsRenderResolution gs) selected
        rendererSetRenderResolution (renderResolutionHeight selected)
        savePreferences gs "preferences.txt"
        guiLogInfo gs $ "[Graphics] Render resolution: " <> renderResolutionName selected
    -- Graphics presets
    handleEvent (ButtonClicked 19030) = do
      writeIORef (gsDrawDistance gs) 64
      writeIORef (gsSSAOEnabled gs) True; rendererSetSSAOEnabled 1
      writeIORef (gsSSAOQuality gs) 0; rendererSetSSAOQuality 0
      writeIORef (gsShadowQuality gs) 0; rendererSetShadowQuality (shadowTierTexels 0)
      writeIORef (gsRTShadowsEnabled gs) False; rendererSetRTShadowsEnabled 0
      writeIORef (gsRTReflectionsEnabled gs) False; rendererSetRTReflectionsEnabled 0
      writeIORef (gsUpscaleEnabled gs) False; rendererSetUpscaleEnabled 0
    handleEvent (ButtonClicked 19031) = do
      writeIORef (gsDrawDistance gs) 128
      writeIORef (gsSSAOEnabled gs) True; rendererSetSSAOEnabled 1
      writeIORef (gsSSAOQuality gs) 1; rendererSetSSAOQuality 1
      writeIORef (gsShadowQuality gs) 1; rendererSetShadowQuality (shadowTierTexels 1)
      writeIORef (gsRTShadowsEnabled gs) False; rendererSetRTShadowsEnabled 0
      writeIORef (gsRTReflectionsEnabled gs) False; rendererSetRTReflectionsEnabled 0
      writeIORef (gsUpscaleEnabled gs) False; rendererSetUpscaleEnabled 0
    handleEvent (ButtonClicked 19032) = do
      writeIORef (gsDrawDistance gs) 256
      writeIORef (gsSSAOEnabled gs) True; rendererSetSSAOEnabled 1
      writeIORef (gsSSAOQuality gs) 2; rendererSetSSAOQuality 2
      writeIORef (gsShadowQuality gs) 2; rendererSetShadowQuality (shadowTierTexels 2)
      -- RT not ready yet — don't enable via presets
      writeIORef (gsRTShadowsEnabled gs) False; rendererSetRTShadowsEnabled 0
      writeIORef (gsRTReflectionsEnabled gs) False; rendererSetRTReflectionsEnabled 0
      writeIORef (gsUpscaleEnabled gs) False; rendererSetUpscaleEnabled 0
    handleEvent (ButtonClicked 19033) = do
      writeIORef (gsDrawDistance gs) 512
      writeIORef (gsSSAOEnabled gs) True; rendererSetSSAOEnabled 1
      writeIORef (gsSSAOQuality gs) 2; rendererSetSSAOQuality 2
      -- Ultra PRESET stops at High (4096), not the 8192 tier. 8192 costs 256 MB of
      -- VRAM and this project is actively fighting VRAM headroom, so the top tier is
      -- opt-in via the slider only -- a preset button should not quadruple shadow
      -- VRAM behind a name that reads as "draw distance 512m".
      writeIORef (gsShadowQuality gs) 2; rendererSetShadowQuality (shadowTierTexels 2)
      -- RT not ready yet — don't enable via presets
      writeIORef (gsRTShadowsEnabled gs) False; rendererSetRTShadowsEnabled 0
      writeIORef (gsRTReflectionsEnabled gs) False; rendererSetRTReflectionsEnabled 0
      writeIORef (gsUpscaleEnabled gs) False; rendererSetUpscaleEnabled 0
    -- SSAO toggle
    -- SSAO quality
    handleEvent (SliderChanged 19035 val) = do
      let q = max 0 (min 2 (round val :: Int))
      writeIORef (gsSSAOQuality gs) q
      rendererSetSSAOQuality (fromIntegral q)
    -- SHADOW-QUALITY SLIDER (2026-08-04). A drag re-fires this every frame at the
    -- same rounded notch, and each engine call that ACTUALLY changes the tier idles
    -- the device and reallocates the shadow map -- so guard on a real change. The
    -- engine no-ops an identical request too (belt and braces), but not paying the
    -- FFI call per frame keeps the drag smooth.
    handleEvent (SliderChanged 19044 val) = do
      let q = max 0 (min 3 (round val :: Int))
      prev <- readIORef (gsShadowQuality gs)
      when (q /= prev) $ do
        rendererSetShadowQuality (shadowTierTexels q)
        -- Read the tier BACK rather than trusting the request. The engine clamps
        -- Ultra (8192) down on any device that cannot back it, and if we stored the
        -- requested tier the panel would keep reading "Ultra - 8192px" while the
        -- engine actually ran 4096. Storing what the engine reports makes the label
        -- incapable of lying, and makes the slider visibly refuse to move past the
        -- device's real ceiling instead of silently pretending.
        actual <- rendererGetShadowQuality
        writeIORef (gsShadowQuality gs) (shadowTexelsToTier actual)
    -- K5 (lane-OP 2026-10-20): 19044 is drawn as a tier combo in Advanced Graphics; a pick is the
    -- same request as a slider notch, so it takes the same guarded set + read-back path.
    -- [SHADOWS-OFF] (2026-11-18): item 4 = "Off" (no casters drawn, maps cleared once to fully lit). Any tier
    -- pick turns shadows back on first, then takes the tier path above; the tier itself is kept while Off.
    -- Only these two explicit choices set the saved state (Just); a tier pick while never-Off leaves it Nothing.
    -- Water quality: ask the engine, then show what it really draws (High falls back to Standard on a card that can't).
    handleEvent (ComboSelected 19047 idx) = do
      rendererSetWaterQuality (if idx == 2 then 2 else 1)
      drawn <- rendererGetWaterQuality
      writeIORef (gsWaterQuality gs) (fromIntegral drawn)
    handleEvent (ComboSelected 19044 4) = do
      off <- readIORef (gsShadowsOff gs)
      unless (off == Just True) $ do
        writeIORef (gsShadowsOff gs) (Just True)
        rendererSetShadowsOff 1
    handleEvent (ComboSelected 19044 idx) = do
      off <- readIORef (gsShadowsOff gs)
      when (off == Just True) $ do
        writeIORef (gsShadowsOff gs) (Just False)
        rendererSetShadowsOff 0
      handleEvent (SliderChanged 19044 (fromIntegral idx))
    -- Upscale sharpness
    handleEvent (SliderChanged 19039 val) = do
      writeIORef (gsUpscaleSharpness gs) val
      rendererSetUpscaleSharpness (realToFrac val)
    handleEvent (MenuItemClicked 7114) = guiTogglePanel gs "EventSearch"
    handleEvent (MenuItemClicked 7115) = guiTogglePanel gs "Landmarks"
    handleEvent (MenuItemClicked 7150) = guiTogglePanel gs "Environment"
    handleEvent (MenuItemClicked 7116) = guiTogglePanel gs "PeopleSearch"
    handleEvent (MenuItemClicked 7117) = guiTogglePanel gs "PlacesSearch"
    handleEvent (MenuItemClicked 7122) = guiTogglePanel gs "GroupSearch"
    handleEvent (MenuItemClicked 7140) = guiTogglePanel gs "Search"
    handleEvent (MenuItemClicked 7123) = guiTogglePanel gs "QuickSearch"
    handleEvent (MenuItemClicked 7124) = guiTogglePanel gs "AboutLand"
    -- Menu bar World items
    handleEvent (MenuItemClicked 7301) = guiTogglePanel gs "Minimap"
    handleEvent (MenuItemClicked 7302) = guiTogglePanel gs "AreaSearch"
    handleEvent (MenuItemClicked 7304) = guiTogglePanel gs "MeshUpload"
    handleEvent (MenuItemClicked 7305) = guiTogglePanel gs "EventSearch"
    handleEvent (MenuItemClicked 7306) = guiTogglePanel gs "Landmarks"
    handleEvent (MenuItemClicked 7307) = guiTogglePanel gs "PeopleSearch"
    handleEvent (MenuItemClicked 7308) = guiTogglePanel gs "PlacesSearch"
    handleEvent (MenuItemClicked 7309) = do
      guiTogglePanel gs "WorldMap"
      writeIORef (wmsNeedsFetch (gsWorldMap gs)) True
    -- Help > About / Commands
    handleEvent (MenuItemClicked 7401) =
      writeIORef (gsAboutOpen gs) True
    handleEvent (ButtonClicked 7402) =
      writeIORef (gsAboutOpen gs) False
    handleEvent (MenuItemClicked 7403) = do
      writeIORef (gsCommandsOpen gs) True
      writeIORef (gsHelpTabRequest gs) (Just 1)
    handleEvent (MenuItemClicked 7405) = do
      writeIORef (gsCommandsOpen gs) True
      writeIORef (gsHelpTabRequest gs) (Just 0)
    handleEvent (ButtonClicked 7404) =
      writeIORef (gsCommandsOpen gs) False
    -- Bottom toolbar panel toggles
    handleEvent (ButtonClicked 7020) = guiTogglePanel gs "Chat"
    handleEvent (ButtonClicked 7021) = guiTogglePanel gs "Friends"
    handleEvent (ButtonClicked 7022) = guiTogglePanel gs "Nearby"
    handleEvent (ButtonClicked 7023) = guiTogglePanel gs "IM"
    -- Owner 09-27 (group notices "too hard to ignore"): while the toolbar Groups button is lit by
    -- unread group chat, a left-click opens THAT conversation (most unread first) and clears its
    -- colour; with nothing unread it toggles the Groups panel as before. Right-click = Ignore: marks
    -- every group conversation read, so the button stops nagging without opening anything.
    handleEvent (ButtonClicked 7024) = do
      sessions <- readIORef (gsIMSessions gs)
      case sortBy (comparing (negate . isUnread . snd))
                  [ ks | ks@(_, s) <- Map.toList sessions, isGroup s, isUnread s > 0 ] of
        ((k, s):_) -> guiOpenGroupIMSession gs k (isPartnerName s) >> guiClearIMUnread gs k
        []         -> guiTogglePanel gs "Groups"
    handleEvent (ButtonRightClicked 7024 _ _) =
      modifyIORef' (gsIMSessions gs) (Map.map (\s -> if isGroup s then s { isUnread = 0 } else s))
    handleEvent (ButtonClicked 7025) = guiTogglePanel gs "Inventory"
    handleEvent (ButtonClicked 7026) = guiTogglePanel gs "Minimap"
    handleEvent (ButtonClicked 7027) = guiTogglePanel gs "AreaSearch"
    handleEvent (ButtonClicked 7028) = guiTogglePanel gs "Perf"
    handleEvent (ButtonClicked 7029) = guiTogglePanel gs "Network"
    handleEvent (ButtonClicked 7030) = guiTogglePanel gs "Console"
    handleEvent (ButtonClicked 7031) = guiTogglePanel gs "Derender"
    handleEvent (ButtonClicked 7032) = guiTogglePanel gs "StatsBar"
    handleEvent (ButtonClicked 7033) = guiTogglePanel gs "EventSearch"
    handleEvent (ButtonClicked 7034) = guiTogglePanel gs "Landmarks"
    handleEvent (ButtonClicked 7035) = guiTogglePanel gs "PeopleSearch"
    handleEvent (ButtonClicked 7036) = guiTogglePanel gs "PlacesSearch"
    handleEvent (ButtonClicked 7037) = do
      guiTogglePanel gs "WorldMap"
      writeIORef (wmsNeedsFetch (gsWorldMap gs)) True
    handleEvent (ButtonClicked 7038) = guiTogglePanel gs "Preferences"
    -- #7 (2026-09-12): the centered Preferences overlay's own [X] (id 2062, NOT a
    -- manifest panel id) clears its independent open flag. Placed before the
    -- generic close guard so the literal id is matched first.
    handleEvent (ButtonClicked 2062) = writeIORef (gsPrefsCenteredOpen gs) False
    handleEvent (ButtonClicked 7039) = guiTogglePanel gs "Worn"
    handleEvent (ButtonClicked 7057) = guiTogglePanel gs "Panels"
    handleEvent (ButtonClicked 7044) = guiTogglePanel gs "QuickSearch"
    handleEvent (ButtonClicked 7045) = guiTogglePanel gs "DockManager"
    handleEvent (ButtonClicked 7046) = guiTogglePanel gs "Emoji"
    handleEvent (ButtonClicked 7047) = guiTogglePanel gs "QuickActions"
    handleEvent (ButtonClicked 7048) = modifyIORef' (gsChatOverlay gs) not
    handleEvent (ButtonClicked 7055) = guiTogglePanel gs "Search"
    handleEvent (ButtonClicked 7056) = guiTogglePanel gs "BuildTools"
    -- Status controls use dedicated toggle IDs. The manifest's 2029/2022
    -- remain X-close-only ButtonClicked actions below.
    handleEvent (ButtonClicked bid)
      | bid == statusGameMenuAction = guiTogglePanel gs "GameMenu"
      | bid == statusNotificationsAction = do
          -- Alerts: with something pending, ONLY the oldest pending item opens in the modal (an
          -- object's offer waits there after its toast, Envy 11-03) and the history stays as it is:
          -- opened together, the history drew over the modal's Accept button (OB4 t0172). The
          -- modal's History link (11904) is the history's door then. Nothing pending: toggle the
          -- history. The rule and its QC: 'IMD.alertsClick'.
          pendingN <- length <$> readIORef (gsPendingNotifs gs)
          histOpen <- Map.findWithDefault False "Notifications" <$> readIORef (gsPanelOpen gs)
          let (openOldest, histOpen') = IMD.alertsClick pendingN histOpen
          when openOldest (void (guiOpenOldestPending gs))
          when (histOpen' /= histOpen) (guiTogglePanel gs "Notifications")
    -- Window close button (X): resolve through the manifest with no numeric
    -- range guard.  Close capability remains explicit so overlay toggle IDs do
    -- not accidentally mutate the panel-open map.
    handleEvent (ButtonClicked bid)
      | Just name <- panelNameFromToggleId bid
      , Just spec <- PanelSpec.lookupPanelSpec name
      , PanelSpec.closePolicy spec == PanelSpec.WindowX = do
          modifyIORef' (gsPanelOpen gs) (Map.insert name False)
          -- Preserve Quick Find's pre-manifest X behavior: closing its emitted
          -- window ID also clears the transient search buffer.
          when (name == "QuickSearch") $
            setFilterBox 22000 (gsUniversalSearch gs) ""   -- [INVSEARCH] the box too
    -- QUARTER-DOCK DRAG (2026-09-14, owner voice 18:25): the panel was dropped
    -- on one of the four gold corner wedges the engine draws during a drag.
    --
    -- The engine sends the panel's WINDOW ID (not its title — 'UIEvent_C' has
    -- no text field), resolved here by 'panelNameFromToggleId', the same public
    -- lookup the title-bar X above uses.
    --
    -- This deliberately routes into 'dockNamedPanel' — the SAME path /dock and
    -- the Dock Manager buttons take — so the drop gets the identical treatment:
    -- 'dockPanel' records the slot, 'RequestPanelDock' emits FloatWindow to
    -- detach the window from any ImGui node (a DOCKED window ignores the
    -- _Always rects), and 'applyDock' then pins the quadrant and prints the
    -- '[Dock] <panel> -> <slot> rect=(...)px' receipt on the next frame.
    -- DOCKBUG (12-13): "then pins" was false for a drop on the corner the panel
    -- ALREADY held (the force-once memo still matched, so only the float ran and
    -- the window sat at the engine's cascade spot). 'forgetRedockedRects' now
    -- makes every dock request re-force its rect.
    handleEvent (PanelDroppedOnCorner windowId wireSlot)
      | Just slot <- dockSlotFromWire wireSlot
      , Just panel <- panelNameFromToggleId windowId = do
          ok <- dockNamedPanel gs panel slot
          when (not ok) $
            guiLogInfo gs ("[Dock] " ++ T.unpack panel ++ " is not dockable")
    handleEvent (PanelDroppedOnCorner windowId wireSlot) =
      guiLogInfo gs ("[Dock] ignored corner drop: window=" ++ show windowId
                     ++ " slot=" ++ show wireSlot)
    -- Dock manager: undock buttons
    handleEvent (ButtonClicked 25001) = undockSlotByKey gs DockTL
    handleEvent (ButtonClicked 25002) = undockSlotByKey gs DockTR
    handleEvent (ButtonClicked 25003) = undockSlotByKey gs DockBL
    handleEvent (ButtonClicked 25004) = undockSlotByKey gs DockBR
    -- Dock manager: built-in layout presets
    handleEvent (ButtonClicked 25010) = applyBuiltinLayout gs "social"
    handleEvent (ButtonClicked 25011) = applyBuiltinLayout gs "explore"
    handleEvent (ButtonClicked 25012) = applyBuiltinLayout gs "build"
    handleEvent (ButtonClicked 25013) = applyBuiltinLayout gs "minimal"
    handleEvent (ButtonClicked 25014) = undockAll (gsDockLayout gs)
    -- Dock manager: quick-assign panel buttons (25100 + panelIdx*4 + slotOff)
    handleEvent (ButtonClicked bid)
      | bid >= 25100
      , bid < 25100 + fromIntegral (length PanelSpec.dockablePanelNames * 4) =
      let panelIdx = fromIntegral ((bid - 25100) `div` 4) :: Int
          slotOff  = fromIntegral ((bid - 25100) `mod` 4) :: Int
          slot = [DockTL, DockTR, DockBL, DockBR] !! slotOff
          panels = PanelSpec.dockablePanelNames
      in if panelIdx >= 0 && panelIdx < length panels
         then do _ <- dockNamedPanel gs (panels !! panelIdx) slot; pure ()
         else pure ()
    -- Emoji picker: append the EMOJI itself to chat input (2026-09-30; was its ":shortcode:", which every
    -- other viewer shows as literal text -- only our own display replaced it).
    handleEvent (ButtonClicked bid) | bid >= 26000 && bid < 26500 =
      let idx = fromIntegral (bid - 26000) :: Int
          allEmojis = concatMap snd emojiList
      in if idx >= 0 && idx < length allEmojis
         then do
              let (_, emoji) = allEmojis !! idx
              -- The ORIGINAL emoji, U+FE0F included: only the picker's button label is stripped (S3 GUI review M1).
              modifyIORef' (gsChatInput gs) (\t -> t <> emoji)
              -- Emoji fix 0 (2026-11-07): the engine's chat box draws its own buffer, never gsChatInput, so the
              -- emoji must go into that buffer. Target rule: the Chat panel's box (1001) when the Chat panel is
              -- open, else the overlay bar's box (1002) when the overlay is on, else 1001 (it shows when Chat opens).
              chatOpen <- Map.findWithDefault False "Chat" <$> readIORef (gsPanelOpen gs)
              ovlOn <- readIORef (gsChatOverlay gs)
              let box = if not chatOpen && ovlOn then 1002 else 1001
              cur <- T.pack <$> getInputBuf box
              let new = cur <> emoji
              -- The box holds 255 bytes; a write past that would cut the emoji's UTF-8 mid-character.
              -- 255 = kFieldBytes - 1 (engine/ui_input_buffers.h: capacity() for legacy slots).
              when (BS.length (TE.encodeUtf8 new) <= 255) $ setInputBuf box (T.unpack new)
         else pure ()
    -- URL clicks (W.urlBase band) are handled in EventHandlers.urlClicked, which has the
    -- ViewerActions a teleport SLURL needs and also resolves links in IM text (bug batch 2, s1).
    -- IM: Mark All Read
    handleEvent (ButtonClicked 8950) =
      modifyIORef' (gsIMSessions gs) $ Map.map (\s -> s { isUnread = 0 })
    -- Quick Actions: panel toggles + state toggles
    handleEvent (ButtonClicked 27020) = readIORef (gsBusyMode gs) >>= guiSetBusyMode gs . not
    handleEvent (ButtonClicked 27021) = modifyIORef' (gsAwayMode gs) not
    handleEvent (ButtonClicked 27030) = guiTogglePanel gs "Preferences"
    handleEvent (ButtonClicked 27031) = guiTogglePanel gs "Inventory"
    handleEvent (ButtonClicked 27032) = do
      guiTogglePanel gs "WorldMap"
      writeIORef (wmsNeedsFetch (gsWorldMap gs)) True
    handleEvent (ButtonClicked 27033) = guiTogglePanel gs "QuickSearch"
    handleEvent (ButtonClicked 27034) = guiTogglePanel gs "EventSearch"
    handleEvent (ButtonClicked 27035) = guiTogglePanel gs "Groups"
    -- Friends online-only toggle
    handleEvent (ButtonClicked bid) | bid == fromIntegral W.friendsOnlineToggle = do
      onlyOnline <- atomicModifyIORef' (gsFriendsOnlineOnly gs) (\v -> (not v, not v))
      guiLogInfo gs $ "[Friends] Filter: " ++ if onlyOnline then "online only" else "all"
    -- Nearby sort toggle
    handleEvent (ButtonClicked 3005) = modifyIORef' (gsNearbySortMode gs) (\m -> if m == 0 then 1 else 0)
    -- Draw distance quick adjust (status bar)
    handleEvent (ButtonClicked 7013) = modifyIORef' (gsDrawDistance gs) (\d -> max 16 (d - 16))
    handleEvent (ButtonClicked 7014) = modifyIORef' (gsDrawDistance gs) (\d -> min 256 (d + 16))
    -- Hide-all-HUDs toggle (status bar; same as F9)
    handleEvent (ButtonClicked 7017) = toggleHudsHidden
    handleEvent (ButtonClicked 7018) = toggleObjectTextHidden
    -- Menu-bar SND (7011) / MUS (7012) buttons: right-click on either opens
    -- Preferences → Audio tab (one-shot gsPrefsForceAudio). Their left-click
    -- toggles live where the audio state/worker are: 7011 (world sounds) in
    -- EventHandlers via guiToggleSoundMuted; 7012 (music) in UIEventDispatch.
    handleEvent (ButtonRightClicked 7011 _ _) = toggleAudioPrefs gs
    handleEvent (ButtonRightClicked 7012 _ _) = toggleAudioPrefs gs
    handleEvent (ButtonClicked 7015) =  -- Status-bar bookmark icon "Add landmark here": save a landmark HERE (named after the region)
      guiLandmarkCreateHere gs ""
    handleEvent (ButtonClicked 7016) = do  -- SLURL to chat
      (cx, cy, cz) <- readIORef (gsCamPosCache gs)
      region <- readIORef (gsRegionNameCache gs)
      let regionEnc = T.replace " " "%20" region
          slurl = "secondlife://" <> regionEnc <> "/"
               <> T.pack (show (round cx :: Int)) <> "/"
               <> T.pack (show (round cy :: Int)) <> "/"
               <> T.pack (show (round cz :: Int))
          maps = "https://maps.secondlife.com/secondlife/" <> regionEnc <> "/"
              <> T.pack (show (round cx :: Int)) <> "/"
              <> T.pack (show (round cy :: Int)) <> "/"
              <> T.pack (show (round cz :: Int))
      guiAddChat gs "[SLURL]" (T.unpack slurl) 0
      guiAddChat gs "" (T.unpack maps) 0
    -- Chat type filter buttons
    handleEvent (ButtonClicked 7040) = writeIORef (gsChatFilter gs) 0
    handleEvent (ButtonClicked 7041) = writeIORef (gsChatFilter gs) 1
    handleEvent (ButtonClicked 7042) = writeIORef (gsChatFilter gs) 2
    handleEvent (ButtonClicked 7043) = writeIORef (gsChatFilter gs) 3
    handleEvent (ButtonClicked bid) | bid == fromIntegral W.scriptDialogIgnore = guiClearScriptDialog gs  -- Ignore script dialog (B1: 7199 -> 34099)
    handleEvent (ButtonClicked 4001) = guiClearDerender gs
    -- Derender list: individual "Show" (un-derender) buttons (4100-4199).
    -- B1 §10.1 CRITICAL: narrowed from <4400 — the 4100-4400 range shadowed the
    -- inspector/profile/context literal arms (4200/4201/4210/4305/4306/4307),
    -- making those 6 buttons dead/wrong-fire (guiUnderender on a bogus index).
    -- 4200-4399 now fall through to their real handlers.
    handleEvent (ButtonClicked eid)
      | eid >= 4100 && eid < 4200 = do
          derendered <- readIORef (gsDerendered gs)
          let items = Set.toList derendered
              idx = fromIntegral (eid - 4100) :: Int
          when (idx < length items) $
            guiUnderender gs (items !! idx)
    handleEvent (ButtonClicked 4306) = guiCloseContextMenu gs  -- Context menu "Close"
    handleEvent (ButtonClicked 4307) = do  -- Context menu "Inspect"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          guiSetPick gs PickedObject
            { poLocalID = cmLocalID cm
            , poFullID = cmFullID cm
            , poName = cmName cm
            , poPosX = 0, poPosY = 0, poPosZ = 0
            , poType = cmObjType cm
            , poOwnerUUID = ""
            , poDescription = ""
            , poGroupUUID = ""
            , poOwnerMask = 0
            , poNextOwnerMask = 0
            , poSaleType = 0
            , poSalePrice = 0
            }
          guiCloseContextMenu gs
        Nothing -> pure ()
    handleEvent (ButtonClicked 4305) = do  -- Context menu "Derender"
      maybeCm <- readIORef (gsContextMenu gs)
      case maybeCm of
        Just cm -> do
          guiDerender gs (cmLocalID cm)
          guiCloseContextMenu gs
        Nothing -> pure ()
    handleEvent (ButtonClicked 4200) = do  -- Inspector "Derender"
      maybePick <- readIORef (gsPickedObject gs)
      case maybePick of
        Just po -> do
          guiDerender gs (poLocalID po)
          guiClearPick gs
        Nothing -> pure ()
    handleEvent (ButtonClicked 4201) = guiClearPick gs  -- Inspector "Close"
    handleEvent (ButtonClicked 4210) = guiClearProfile gs  -- Profile "Close"
    -- Popup title-bar close (X) buttons: ids 2100-2110 (2103 skipped: restart banner has no title bar)
    handleEvent (ButtonClicked 2100) = guiClearScriptDialog gs  -- Script Dialog window X
    handleEvent (ButtonClicked 2112) = guiClearLoadURL gs  -- llLoadURL prompt window X (opens nothing)
    -- llLoadURL prompt: Open hands an http(s) URL to the system browser (the person's click, never on receive)
    handleEvent (ButtonClicked bid) | bid == fromIntegral W.loadUrlOpen = do
      mp <- readIORef (gsLoadURLPrompt gs)
      case mp of
        Just m | ScriptPrompts.loadUrlOpenable (ScriptPrompts.luURL m) -> do
          let u = T.unpack (ScriptPrompts.luURL m)
          r <- openURLInBrowser u
          case r of
            Right () -> pure ()
            Left why -> do
              copied <- setClipboardText u
              guiAddChat gs "[URL]" ("Could not open the browser (" ++ why ++ ")"
                                     ++ (if copied then "; the link is copied: " else ". The link: ") ++ u) 0
        _ -> pure ()
      guiClearLoadURL gs
    handleEvent (ButtonClicked bid) | bid == fromIntegral W.loadUrlIgnore = guiClearLoadURL gs
    -- llMapDestination prompt: the window X and Ignore dismiss it (moves nothing). Teleport is handled in
    -- EventHandlers, which has the viewer actions: it reads the offer, clears it and teleports.
    handleEvent (ButtonClicked 2113) = guiClearScriptTp gs
    handleEvent (ButtonClicked bid) | bid == fromIntegral W.scriptTpIgnore = guiClearScriptTp gs
    handleEvent (ButtonClicked 2101) = do  -- Notification modal window X (dismiss, no reply)
      activeId <- readIORef (gsActiveModal gs)
      case activeId of
        Just nid -> guiDismissPendingNotif gs nid
        Nothing  -> pure ()
    -- Notification modal "History" link: closes the modal and opens the history (the Alerts button
    -- opens only the modal while something is pending). Opened over a live modal, the history
    -- covered its Accept / Decline (OB5 t0191, Envy 11-03). The item stays pending (the badge keeps
    -- its count) and the Alerts button reopens it on top.
    handleEvent (ButtonClicked 11904) = do
      writeIORef (gsActiveModal gs) Nothing
      modifyIORef' (gsPanelOpen gs) (Map.insert "Notifications" True)
    handleEvent (ButtonClicked 2102) = guiClosePayDialog gs  -- Pay dialog window X
    handleEvent (ButtonClicked 2104) = guiClearPick gs  -- Inspector window X
    handleEvent (ButtonClicked 2105) = guiClearProfile gs  -- Profile window X
    handleEvent (ButtonClicked 2106) = guiCloseGroupInfo gs  -- Group Info window X
    handleEvent (ButtonClicked 2107) = writeIORef (gsNoticeSending gs) False  -- Send Notice window X
    handleEvent (ButtonClicked bid) | bid == 2114 || bid == fromIntegral W.groupJoinCancel =
      writeIORef (gsGroupJoinAsk gs) Nothing  -- Join group window X / Cancel (joins nothing)
    handleEvent (ButtonClicked bid) | bid == 2115 || bid == fromIntegral W.debitAskCancel =
      writeIORef (gsDebitAsk gs) Nothing  -- "take L$" question X / Cancel (grants nothing; the toast stays)
    handleEvent (ButtonClicked 2108) = writeIORef (gsCommandsOpen gs) False  -- Commands help window X
    handleEvent (ButtonClicked 2109) = writeIORef (gsAboutOpen gs) False  -- About window X
    handleEvent (ButtonClicked eid)
      | eid >= 9200 && eid < 9300 =
          -- Nearby avatar IM button: EventHandlers.handleUIEvents opens it, mapping the
          -- DISPLAY row back to its avatar (A9). Opening it here too, by gsNearby index,
          -- added a second conversation with the wrong avatar.
          pure ()
      | eid >= 9300 && eid < 9400 = do
          -- Nearby avatar Profile button — handled in WorldDemo (needs UDP)
          pure ()
      -- B1 dispatcher-dedup: removed a dead duplicate un-derender ("Show") arm
      -- for 4100-4199 that lived here. The canonical narrowed arm at the top of
      -- the ButtonClicked chain (see "B1 §10.1 CRITICAL", ~line 744) always
      -- matches this range first, so this copy was unreachable. Do not re-add.
      | eid >= fromIntegral W.invItemBase && eid < fromIntegral (W.invItemBase + W.invItemSpan) = do
          -- Exact inventory item action — handled in InventoryHandler.
          pure ()
      | eid >= fromIntegral W.invFolderBase && eid < fromIntegral (W.invFolderBase + W.invFolderSpan) = do
          -- Exact inventory folder action — handled in InventoryHandler.
          pure ()
      | eid >= 12900 && eid < 13800 = do
          -- Inventory item click — handled in OpenGirl.hs
          pure ()
      | eid == 13001 || eid == 13002 || eid == 13010 || eid == 13014
        || eid == 13015 || eid == 13019 || eid == 13020 || eid == 13021
        || eid == 13022 || eid == 13023 || eid == 13024 || eid == 13025
        || eid == 13011 || eid == 13012 || eid == 13013 || eid == 13016
        || eid == 13017 || eid == 13026 || eid == 13027 || eid == 13028
        || eid == 13029 || eid == 13030 || eid == 13031 = do
          -- Inventory action buttons — handled in OpenGirl.hs
          pure ()
      | eid >= 13100 && eid < 13200 = do
          -- Folder context menu trigger — handled in OpenGirl.hs
          pure ()
      | Just (toast, W.ToastDismiss) <- W.toastButtonAt (fromIntegral eid) =
          guiDismissToast gs (fromIntegral toast)
    -- Mute list: Unmute, by the person's slot. [UNMUTE-ONE] The row is gone with the click and the next one lies under
    -- the mouse: for 0.7 s after it no Unmute counts, or a double click frees the next person, too.
    handleEvent (ButtonClicked eid)
      | Just slot <- W.unmuteButtonAt (fromIntegral eid) = do
          now <- getCurrentTime
          freedAt <- readIORef (gsUnmutedAt gs)
          slots <- readIORef (gsFriendSlots gs)
          unless (maybe False (\t -> let d = diffUTCTime now t in d >= 0 && d < 0.7) freedAt) $
            forM_ [u | (u, s) <- Map.toList slots, s == slot] $ \u -> do
              writeIORef (gsUnmutedAt gs) (Just now)
              guiUnmuteAvatar gs u
    -- Group Chat panel events: search (9101), its tabs (WidgetIds.IMGroupTab), its buttons (WidgetIds.groupChatButton)
    handleEvent (TextChanged 9101) = do
      text <- getLastInputText
      writeIORef (gsGroupChatSearch gs) (T.pack text)
    handleEvent evt@(TabChanged tid _)
      | Just (_, W.IMGroupTab) <- W.imButtonAt (fromIntegral tid) = do _ <- handleGroupChatEvent gs evt; pure ()
    handleEvent evt@(ButtonClicked eid)
      | isJust (W.groupChatButtonAt (fromIntegral eid)) = do _ <- handleGroupChatEvent gs evt; pure ()
    handleEvent _ = pure ()
    -- Fold a camera-default UI event into gsCamDefaults and persist on change.
    applyCamDefault ev = do
      old <- readIORef (gsCamDefaults gs)
      let new = handleCameraDefaultEvent ev old
      when (new /= old) $ do
        writeIORef (gsCamDefaults gs) new
        saveCameraDefaults new
    -- Same shape for the Avatars panel prefs: fold, and persist only on an EFFECTIVE
    -- change so a slider drag writes the file once per step rather than once per frame.
    applyAvatarPref ev = do
      old <- readIORef (gsAvatarPrefs gs)
      let new = handleAvatarPrefEvent ev old
      when (new /= old) $ do
        writeIORef (gsAvatarPrefs gs) new
        saveAvatarPrefs new

-- | [ELLIE-LOOK] bug 3 BLAND (2026-12-07): mockup r2 design A, approved by Envy
-- (LocalDir/devfix_1207/ellie_bland/ELLIE_BLAND_MOCKUP_r2.png, 428D6E73). A lilac
-- header band with her E badge, name and a status light ('Ellie.ellieStatusLight'); her
-- greeting and the "try asking me" buttons while the transcript is empty; the provider
-- list folded behind a Providers button, and opened by itself when the active provider
-- cannot talk ('Ellie.ellieSignInOffer': offer a signed-in one = A3; dim the buttons only
-- when none can = A4).
-- W4: every size below is a scale-1 pixel (body font 20 px) times the user UI scale
-- (1.5 by default on a 3840 screen; the theme and font already grow with it, the
-- declared sizes did not: 430 x 520 raw was 2/3 of its intended size there). Ellie is
-- NOT in 's3ScaledPanels', so nothing here is scaled twice. The transcript fills the
-- window (negative child height). Header positions are local to the header's own child,
-- so no title-bar height is guessed; its band is drawn wider than any window and the
-- child clips it to the panel width. Only existing UICmd primitives.
-- Design A build (Envy GO 2026-12-07 15:33): the provider list is one compact row per
-- provider ('EllieRows.ellieProviderCard'); the Providers button sits at the band's top
-- right ('EllieRows.ellieRightColumn'; still hidden while an offer holds the list open, where
-- it could not fold anything); the default size is 645 x 780 at UI scale 1.5, capped by the
-- work band (@band@ = its width and height; ignored while it is degenerate, so a first frame
-- before the window has a size cannot save a tiny default). A size saved in the layout file
-- still wins (FirstUseEver). Backlog (a) (2026-12-08): the first-use spot is the band's centre
-- ('ellieDeclaredPlacement'; @band@ is now its width, top and height).
-- PIN_RENDER (panel build on hs-render; reads and writes render-thread-only refs).
renderElliePanel :: Float -> (Float, Float, Float) -> Ellie.EllieState -> IO [UICmd]
renderElliePanel uiScale band state = do
  ellieKickProbeOnOpen state
  -- [TPV-2e] Ellie keeps (and resends) handle text ("avatar 3"); the owner reads names.
  -- Screen only: the local handle table never leaves the viewer.
  handles <- readIORef (Ellie.ellieAvatarHandles state)
  let shown = Ellie.displayWithAvatarNames handles . Ellie.ellieWithoutDetail
  lines0 <- map (\line -> line { Ellie.ellieLineText = shown (Ellie.ellieLineText line) }) . toList
              <$> readIORef (Ellie.ellieLines state)
  result <- shown <$> readIORef (Ellie.ellieResult state)
  pending <- readIORef (Ellie.elliePending state)
  pendingPlace <- readIORef (Ellie.elliePendingPlace state)
  held <- readIORef (Ellie.ellieHeld state)
  questionOut <- readIORef (Ellie.ellieInFlight state)
  scrollBottom <- readIORef (Ellie.ellieScrollBottom state)
  when scrollBottom (writeIORef (Ellie.ellieScrollBottom state) False)
  status <- readIORef (Ellie.ellieStatus state)
  fault <- readIORef (Ellie.ellieTurnFault state)
  foldOpen <- readIORef (Ellie.ellieProvidersOpen state)
  -- the same overlay the header and the provider rows read ([ELLIE-AUTH K])
  probes <- Ellie.ellieTurnAuthOverlay <$> readIORef (Ellie.ellieTurnAuthRejected state)
    <*> readIORef (Ellie.ellieAuthProbes state)
  active <- readIORef (Ellie.ellieActiveProvider state)
  entries <- readIORef (Ellie.ellieProviderMenu state)
  let s = uiScale / 1.5          -- the user UI scale ('gsUiScale')
      px v = v * s
      activeEntry = Ellie.ellieHeaderActiveEntry (Ellie.ellieScriptedSeam state) probes active entries
      (light, lightWords) = Ellie.ellieStatusLight status activeEntry fault
      (lr, lg, lb) = Ellie.ellieLightColour light
      -- the selector's own slots, so the offer's buttons fire the selector's Use / Sign in ids
      slots = take W.ellieProviderSlots (map (EllieProviders.withAuthProbe probes) entries)
      offer
        | Ellie.ellieScriptedSeam state = Ellie.EllieOfferNone
        | otherwise = Ellie.ellieSignInOffer active slots
      offering = offer /= Ellie.EllieOfferNone
      dimAll = offer == Ellie.EllieOfferNoneUsable
      headH = fromIntegral (floor (px 112) :: Int)
      headPaint = [DrawRectFilledRounded 0 0 8000 headH 0.17 0.13 0.25 0]
      foldW = px 140
      foldButton =
        [ SetCursorPos 0 (px 14)
        , ColorButtonSized (fromIntegral W.ellieProvidersToggle)
            (if foldOpen then "Hide providers##ellie_fold" else "Providers##ellie_fold")
            0.23 0.20 0.33 foldW (px 34) ]
      header
        | offering = [BeginChild "##ellie_head" 0 headH False] ++ headPaint ++ headLeft ++ [EndChild]
        | otherwise = EllieRows.ellieRightColumn s "##ellie_head" headH (foldW + px 14) headPaint headLeft foldButton
      headLeft =
        [ DrawCircleFilled (px 56) (px 56) (px 40) 0.78 0.58 0.92
        , DrawCircleFilled (px 56) (px 56) (px 36) 0.31 0.21 0.47
        , SetCursorPos (px 44) (px 33)
        , PushFont (px 40) True, ColorText "E" 1 1 1, PopFont
        , SetCursorPos (px 110) (px 6)
        , PushFont (px 30) True, ColorText "Ellie" 1 1 1, PopFont
        , SetCursorPos (px 112) (px 44)
        , ColorText "Your Second Life helper" 0.80 0.73 0.92
        , DrawCircleFilled (px 120) (px 87) (px 6) lr lg lb
        , SetCursorPos (px 132) (px 76)
        , ColorText lightWords lr lg lb
        ]
      speakerLine (name, (r, g, b)) body =
        [PushFont 0 True, ColorText name r g b, PopFont] ++ ellieTextCommands body ++ [Spacer (px 6)]
      ellieName = ("Ellie" :: Text, (0.78, 0.58, 0.92))
      renderLine line = case Ellie.ellieLineSpeaker line of
        Ellie.OwnerSpeaker -> speakerLine ("You", (0.45, 0.75, 0.95)) (Ellie.ellieLineText line)
        Ellie.EllieSpeaker -> speakerLine ellieName (Ellie.ellieLineText line)
      (chipBase, (cr, cg, cb), (tr, tg, tb))
        | dimAll = (W.ellieTryAskDeadBase, (0.13, 0.12, 0.17), (0.37, 0.35, 0.44))
        | otherwise = (W.ellieTryAskBase, (0.23, 0.18, 0.37), (0.61, 0.53, 0.74))
      tryAsking =
        [Spacer (px 4), PushFont (px 15) True, ColorText "TRY ASKING ME" tr tg tb, PopFont]
        ++ concat
          [ ColorButtonSized (fromIntegral (chipBase + i)) (label <> "##ellie_try" <> T.pack (show i))
              cr cg cb (px 248) (px 40)
            : [SameLine | even i]
          | (i, label) <- zip [0 :: Int ..] Ellie.ellieTryAsking ]
      offerBlock = case offer of
        Ellie.EllieOfferSwitch ia a ib b ->
          speakerLine ellieName (Ellie.ellieOfferLine a b)
          ++ [ ColorButton (fromIntegral (W.ellieProviderUseBase + ib))
                 ("Use " <> Ellie.epeLabel b <> "##ellie_offer_use") 0.50 0.38 0.72 ]
          ++ (let signInButton label =     -- the same button the provider's own row has
                    [ SameLine
                    , ColorButton (fromIntegral (W.ellieProviderSignInBase + ia))
                        (label <> "##ellie_offer_signin") 0.23 0.20 0.33 ]
              in case Ellie.ellieProviderRowButton active a of
                   Ellie.EllieRowInstall -> signInButton "Install"
                   Ellie.EllieRowSignIn -> signInButton ("Sign in to " <> Ellie.epeLabel a)
                   _ -> [])
          ++ [Spacer (px 8)]
        Ellie.EllieOfferNoneUsable -> speakerLine ellieName (Ellie.ellieNothingUsableLine active slots)
        Ellie.EllieOfferNone -> []
      greeting
        | null lines0 && not offering = speakerLine ellieName Ellie.ellieGreeting
        | otherwise = []
      -- A notice that waits for its OK has the pane to itself and is read from its first line: with
      -- large text in a small window its end alone was in sight, above the button that agrees to it.
      -- A pane of its own, because no command scrolls to a line in the middle of the chat.
      noticeWaits = held /= Nothing
      paneId = if noticeWaits then "##ellie_notice" else "##ellie_scrollback"
      transcript
        | noticeWaits = noticeBlock ++ offerBlock
        | otherwise = greeting ++ concatMap renderLine lines0 ++ offerBlock
            ++ (if Ellie.ellieNothingAnswered lines0 && not working then tryAsking else [])
      working = questionOut || status `elem` [Ellie.EllieProviderWorking, Ellie.EllieProviderAnswering]
      -- the notice before the first question to a company, under the question it holds
      noticeBlock = case held of
        Nothing -> []
        Just (EllieNotice.EllieHeld question notice) ->
          speakerLine ("You", (0.45, 0.75, 0.95)) (EllieNotice.ellieNoticeQuestion question)
          ++ speakerLine ellieName (T.intercalate "\n\n" (EllieNotice.ellieNoticeLines notice))
      -- the footer does not repeat what the transcript shows (its older lines too: such a line
      -- came back under the box with every question and pushed the box up and down)
      -- [r4] nor one Ellie's offer already says in her words (A3 / A4): a not-signed-in
      -- provider's start-up error ("Ellie is not signed in to ...; zero provider attempts")
      -- sat under her offer line, which mockup r2 does not draw
      -- It stands ABOVE the box in a child of fixed height, so the box never moves under the mouse.
      resultCmd = case ellieResultCommands (Ellie.ellieResultLine offering lines0 result) of
        [] -> []
        said -> [BeginChild "##ellie_result" 0 (px 48) False] ++ said ++ [EndChild]
      -- both ends stay readable: the place's name and, after it, its region
      goLabel place
        | T.length place > 60 = T.take 28 place <> "..." <> T.takeEnd 29 place
        | otherwise = place
      proposalRow = case pending of
        _ | Just (EllieNotice.EllieHeld _ notice) <- held ->
          [ ColorButton (fromIntegral W.ellieNoticeOk) (goLabel (EllieNotice.ellieNoticeOkLabel notice)) 0.25 0.62 0.48, SameLine
          , ColorButton (fromIntegral W.ellieNoticeNo) "Not now" 0.23 0.20 0.33 ]
        Nothing -> []
        Just _ | not (T.null pendingPlace) ->   -- a teleport: the button names the real destination
          [ ColorButton (fromIntegral W.ellieConfirm) ("Go to " <> goLabel pendingPlace) 0.25 0.62 0.48, SameLine
          , ColorButton (fromIntegral W.ellieReject) "Stay here" 0.65 0.28 0.34 ]
        Just _ ->
          [ ColorText "Shall I go ahead?" 0.90 0.90 0.93, SameLine
          , ColorButton (fromIntegral W.ellieConfirm) "Confirm" 0.25 0.62 0.48, SameLine
          , ColorButton (fromIntegral W.ellieReject) "Reject" 0.65 0.28 0.34 ]
      footerH = px 42 + (if null proposalRow then 0 else px 40) + (if null resultCmd then 0 else px 54)
      (sr, sg, sb) = if dimAll then (0.23, 0.20, 0.28) else (0.50, 0.38, 0.72)
      scrollCmd = if scrollBottom then [SetScrollY (if noticeWaits then 0 else 999999.0)] else []
  providerBlock <- if foldOpen || offering then renderEllieProviderSelector s state else pure []
  pure $
    ellieDeclaredPlacement uiScale band
    ++ [ PanelSpec.panelWindowCommand "Ellie" ]
    ++ header
    ++ providerBlock
    ++ [Spacer (px 4), BeginChild paneId 0 (negate footerH) True]
    ++ transcript
    ++ scrollCmd
    ++ [EndChild]
    ++ resultCmd
    ++ proposalRow
    ++ [ InputTextPersist (fromIntegral W.ellieInput) "##ellie_input" (px 456)
       , SameLine
       , ColorButton (fromIntegral W.ellieSend) "Send" sr sg sb
       ]
    ++ [EndWindow]

-- | Backlog (a) (Envy GO 2026-12-08): Ellie's declared first-use placement, before her window.
-- Size: the design-A default 645 x 780 at UI scale 1.5, capped by a real work band (>= 200 px,
-- so a degenerate first-frame band cannot save a tiny default). Position: that size CENTRED on the
-- band (top = menu + status bar bottom), never above its top or left of 0. Both commands are
-- FirstUseEver in the engine (renderer_c_api.cpp UI_SET_WINDOW_POS / _SIZE): they apply only
-- while the layout file has no Ellie entry, so a moved, resized or docked Ellie keeps its spot,
-- and a quarter slot strips them ('applyDock'). x >= 0 always, so never the engine's (-1,-1) mouse
-- sentinel. FREE (pure; called from the PIN_RENDER panel build). m31 ELLIE_CENTRE_GATE checks it.
ellieDeclaredPlacement :: Float -> (Float, Float, Float) -> [UICmd]
ellieDeclaredPlacement uiScale (bandW, bandTop, bandH) =
  [ SetWindowPos (max 0 ((bandW - w) / 2)) (bandTop + max 0 ((bandH - h) / 2))
  , SetWindowSize w h
  , SetWindowMinSize (px 400) (px 480)
  ]
  where
    px v = v * (uiScale / 1.5)
    capTo b v = if b >= px 200 then min v b else v
    w = capTo bandW (px 645)
    h = capTo bandH (px 780)
{-# INLINE ellieDeclaredPlacement #-}

-- | [ELLIE-AUTH] window-open edge (Ellie or Ellie Controls): no frame drew an Ellie
-- panel in the last 1 s. The probe itself runs on its own thread. [ELLIE-LOOK] split out
-- of the selector: the Ellie panel now folds the selector away, and the probe must still
-- run when the panel opens (a second call in the same frame sees a fresh stamp: no-op).
ellieKickProbeOnOpen :: Ellie.EllieState -> IO ()
ellieKickProbeOnOpen state = do
  nowNs <- getMonotonicTimeNSec
  lastSeenNs <- readIORef (Ellie.ellieAuthPanelSeenNs state)
  writeIORef (Ellie.ellieAuthPanelSeenNs state) nowNs
  when (nowNs - lastSeenNs > 1000000000) (EllieProviders.kickEllieAuthProbeIfStale state)

-- | [ELLIE-AUTH r3/r5] The header line both Ellie panels draw: the ACTIVE provider's
-- observed sign-in ('Ellie.ellieHeaderStatus'), not "the bridge was built". The
-- entry is chosen by the pure 'Ellie.ellieHeaderActiveEntry' (QC'd): the roster
-- entry the active choice names, with the same probe cache the rows overlay. r5: it
-- no longer looks at 'Ellie.ellieProviderOverride' (every real provider sits there
-- too, which made r3 draw "Provider: ready" over a rejected sign-in). Only the offline
-- scripted seam (OPENGIRL_ELLIE_SCRIPTED_PROVIDER=1) keeps the plain label. r7: the
-- seam flag is 'Ellie.ellieScriptedSeam', read once when the state is made; this
-- runs on every frame a panel draws and no longer looks the variable up.
ellieHeaderCmd :: Ellie.EllieState -> IO UICmd
ellieHeaderCmd state = do
  status <- readIORef (Ellie.ellieStatus state)
  -- [ELLIE-AUTH K] a real turn's "auth" outranks the probe ('Ellie.ellieTurnAuthOverlay').
  probes <- Ellie.ellieTurnAuthOverlay <$> readIORef (Ellie.ellieTurnAuthRejected state)
    <*> readIORef (Ellie.ellieAuthProbes state)
  active <- readIORef (Ellie.ellieActiveProvider state)
  entries <- readIORef (Ellie.ellieProviderMenu state)
  let activeEntry =
        Ellie.ellieHeaderActiveEntry (Ellie.ellieScriptedSeam state) probes active entries
      (label, (r, g, b)) = Ellie.ellieHeaderStatus status activeEntry
  pure (ColorText label r g b)

-- | 2026-09-13: the provider selector, shared verbatim by the Ellie panel and
-- the Esc-menu Ellie Controls panel so both surfaces are the same control.
--
-- [ELLIE-LOOK] design A (2026-12-07): one compact row per configured provider -- dot
-- (filled = active), name, coloured status word, ONE right-aligned Sign in / Use button
-- -- and a small Refresh at the list's end ('EllieRows.ellieProviderCard', QC'd). The
-- environment-variable line is gone. Sign-in state is the presence of that provider's
-- credential file plus what a probe or a real turn observed -- never the file's contents.
-- @s@ = the user UI scale (the card's sizes are mockup r2's at scale 1.5).
renderEllieProviderSelector :: Float -> Ellie.EllieState -> IO [UICmd]
renderEllieProviderSelector s state = do
  -- [ELLIE-AUTH] window-open edge; [ELLIE-LOOK] now shared with the Ellie panel.
  ellieKickProbeOnOpen state
  -- [ELLIE-AUTH K] the rows read the same overlay as the header.
  probes <- Ellie.ellieTurnAuthOverlay <$> readIORef (Ellie.ellieTurnAuthRejected state)
    <*> readIORef (Ellie.ellieAuthProbes state)
  entries <- map (EllieProviders.withAuthProbe probes) <$> readIORef (Ellie.ellieProviderMenu state)
  active <- readIORef (Ellie.ellieActiveProvider state)
  notice <- readIORef (Ellie.ellieProviderNotice state)
  let slots = take W.ellieProviderSlots (zip [0 :: Int ..] entries)
      noticeCmds
        | T.null notice = []
        | otherwise = [ColorText notice 0.86 0.78 0.52]
  pure $ case slots of
    [] ->
      [ ColorText "No Ellie providers are configured (ellie-providers.json)." 0.86 0.52 0.56
      , ColorButton (fromIntegral W.ellieProviderRefresh) "Refresh##ellie_refresh"
          0.30 0.36 0.44
      ]
    _ -> EllieRows.ellieProviderCard s active slots ++ noticeCmds

-- | 2026-09-13: the "Ellie Controls" panel, opened by the Esc menu's Ellie
-- entry. It is the provider selector on its own, so the owner can switch model
-- providers without opening the chat panel.
renderEllieControlsPanel :: Ellie.EllieState -> Float -> Float -> Float -> IO [UICmd]
renderEllieControlsPanel state uiScale winW winH = do
  headerCmd <- ellieHeaderCmd state
  selector <- renderEllieProviderSelector (uiScale / 1.5) state
  let w = max 460 (winW * (860 / 3840))
      h = max 300 (winH * (620 / 2160))
  pure $
    [ SetWindowPos ((winW - w) / 2) ((winH - h) / 2)
    , SetWindowSize w h
    , PanelSpec.panelWindowCommand "EllieControls"
    , ColorText "ELLIE CONTROLS" 0.78 0.58 0.92
    , headerCmd
      -- One item, so it wraps with the window; two broke badly in a narrow one.
    , UIText ("Ellie sends nothing until you ask her something. Then the company with the "
        <> "filled dot answers. You sign in on its own page, in your browser.")
    ]
    ++ selector
    ++ [EndWindow]

-- | Render prose whole: one item, which the marshaller ('cmdsToRaws') sends past the
-- 127-byte text field as head + CONT slices and ImGui wraps to the child/window width.
-- Shared by transcript lines and the action-result footer because both were truncated
-- in the first live gate (and then broke every 127 B under the old per-chunk rows).
ellieTextCommands :: Text -> [UICmd]
ellieTextCommands t = [UIText t]

ellieResultCommands :: Text -> [UICmd]
ellieResultCommands text
  | T.null text = []
  | otherwise = [ColorText text 0.72 0.78 0.86]

-- | Panel control window: checkboxes to toggle panels on/off, organized by category.
-- | GUI-6 (2026-09-20, dC): the Panels panel also carries the ENGINE checkbox.
--
-- The engine's own "Engine" stats window (overlay_system.cpp's Begin("Engine", ...)) is not
-- a Haskell panel and has no toggle id, so it cannot be one of the manifest checkboxes
-- below: its state is read from the engine every frame
-- (renderer_get_engine_panel_visible) and the checkbox writes it back
-- (renderer_set_engine_panel_visible).  It is an ADDITIONAL gate on top of the F1
-- debug-overlay toggle, default ON, so nothing on screen changes until the box is used.
renderPanelControl :: Map.Map Text Bool -> Bool -> [UICmd]
renderPanelControl panels enginePanelVisible =
  let isOpen name = Map.findWithDefault False name panels
  in [ PanelSpec.panelWindowCommand "Panels"
     -- Communicate
     , ColorText "Communicate" 0.4 0.7 0.9
     , Checkbox (panelToggleId "Chat")      "Chat"       (isOpen "Chat")
     , Checkbox (panelToggleId "IM")        "IMs"        (isOpen "IM")
     , Checkbox (panelToggleId "GroupChat") "Group Chat"  (isOpen "GroupChat")
     , Checkbox (panelToggleId "Friends")   "Friends"    (isOpen "Friends")
     , Checkbox (panelToggleId "Nearby")    "Nearby"     (isOpen "Nearby")
     , Checkbox (panelToggleId "Groups")    "Groups"     (isOpen "Groups")
     , Checkbox (panelToggleId "MuteList")  "Mute List"  (isOpen "MuteList")
     , Checkbox (panelToggleId "Ellie")     "Ellie"      (isOpen "Ellie")
     , Separator
     -- World
     , ColorText "World" 0.4 0.9 0.7
     , Checkbox (panelToggleId "Minimap")      "Minimap"       (isOpen "Minimap")
     , Checkbox (panelToggleId "WorldMap")     "World Map"     (isOpen "WorldMap")
     , Checkbox (panelToggleId "Landmarks")    "Landmarks"     (isOpen "Landmarks")
     , Checkbox (panelToggleId "Environment")  "Environment"   (isOpen "Environment")
     , Checkbox (panelToggleId "Search")       "Search"        (isOpen "Search")
     , Checkbox (panelToggleId "AreaSearch")   "Area Search"   (isOpen "AreaSearch")
     , Checkbox (panelToggleId "EventSearch")  "Event Search"  (isOpen "EventSearch")
     , Checkbox (panelToggleId "PeopleSearch") "People Search" (isOpen "PeopleSearch")
     , Checkbox (panelToggleId "PlacesSearch") "Places Search" (isOpen "PlacesSearch")
     , Checkbox (panelToggleId "GroupSearch")  "Group Search"  (isOpen "GroupSearch")
     , Checkbox (panelToggleId "AboutLand")    "About Land"    (isOpen "AboutLand")
     , Checkbox (panelToggleId "RegionInfo")   "Region Info"   (isOpen "RegionInfo")
     , Checkbox (panelToggleId "Music")        "Music Player"  (isOpen "Music")
     , Checkbox (panelToggleId "DJ")           "On Air"        (isOpen "DJ")
     , Separator
     -- Avatar
     , ColorText "Avatar" 0.9 0.7 0.4
     , Checkbox (panelToggleId "Inventory")    "Inventory"     (isOpen "Inventory")
     , Checkbox (panelToggleId "Worn")         "Currently Worn" (isOpen "Worn")
     , Checkbox (panelToggleId "Outfits")      "Outfits"       (isOpen "Outfits")
     , Checkbox (panelToggleId "RecentItems")  "Recent Items"  (isOpen "RecentItems")
     , Checkbox (panelToggleId "AvatarEditor") "My avatar"     (isOpen "AvatarEditor")
     , Separator
     -- Build
     , ColorText "Build" 0.9 0.9 0.4
     , Checkbox (panelToggleId "BuildTools") "Build Tools" (isOpen "BuildTools")
     , Checkbox (panelToggleId "LandTools")  "Land Tools"  (isOpen "LandTools")
     , Checkbox (panelToggleId "MeshUpload") "Upload a model (check only)" (isOpen "MeshUpload")
     , Separator
     -- Develop
     , ColorText "Develop" 0.7 0.5 0.9
     , Checkbox (panelToggleId "Console")       "Console"       (isOpen "Console")
     , Checkbox (panelToggleId "Perf")          "Performance"   (isOpen "Perf")
     , Checkbox (panelToggleId "Network")       "Network"       (isOpen "Network")
     , Checkbox (panelToggleId "Derender")      "Derender"      (isOpen "Derender")
     , Checkbox (panelToggleId "Notifications") "Notifications" (isOpen "Notifications")
     , Checkbox (panelToggleId "Preferences")   "Preferences"   (isOpen "Preferences")
     , Checkbox (panelToggleId "Voice")         "Voice"         (isOpen "Voice")
     , Checkbox (panelToggleId "RLV")           "RLV"           (isOpen "RLV")
     , Checkbox (panelToggleId "BabyGrid")      "BabyGrid"      (isOpen "BabyGrid")
     -- GUI-6 (2026-09-20, dC): the engine's "Engine" stats window.  Not a manifest panel
     -- (the engine owns the window; there is no Haskell render owner and no toggle id), so
     -- it is a literal widget id and its handler lives in the CheckboxToggled clause.
     , Checkbox 19250 "Engine" enginePanelVisible
     , EndWindow
     ]

-- | Console panel: scrolling log with filter buttons, text search, and color-coded severity.
renderConsole :: GUIState -> IO [UICmd]
renderConsole gs = do
  entries <- readIORef (gsConsoleLog gs)
  scrollBottom <- readIORef (gsConsoleScrollBottom gs)
  minLevel <- readIORef (gsConsoleFilter gs)
  searchText <- readIORef (gsConsoleSearch gs)
  let needle = T.toLower searchText
      levelFiltered = filter (\e -> leLevel e >= minLevel) (toList entries)
      allMsgs = if T.null needle then levelFiltered
                else filter (\e -> T.isInfixOf needle (T.toLower (leMessage e))) levelFiltered
      -- Limit to last 100 entries to reduce UICmd count (ImGui processes all, even clipped)
      msgs = drop (max 0 (length allMsgs - 100)) allMsgs
      logCmds = rowsOrNoMatches searchText (null allMsgs) (concatMap renderLogEntry msgs)
      scrollCmd = if scrollBottom then [SetScrollY 999999.0] else []
      filterBtns = [ Button 7001 "All"
                   , SameLine, Button 7002 "Info+"
                   , SameLine, Button 7003 "Warn+"
                   , SameLine, Button 7004 "Err"
                   , SameLine, Button 7005 "Clear"
                   , SameLine, Button 7050 "Copy"
                   , Tooltip "Copy all visible log entries to clipboard"
                   , SameLine
                   , ColorText (T.pack $ " (" ++ show (length msgs) ++ ")") 0.5 0.5 0.5
                   ]
  writeIORef (gsConsoleScrollBottom gs) False
  let (cx, cy) = panelCascadePos 2001
  return $ [ SetWindowPos cx cy, PanelSpec.panelWindowCommand "Console" ]
        ++ filterBtns
        ++ [ filterBoxCmd 3009
           , Separator
           , BeginChild "##console_scroll" 0 0 False ]
        ++ logCmds
        ++ scrollCmd
        ++ [ EndChild
           , EndWindow ]

renderLogEntry :: LogEntry -> [UICmd]
renderLogEntry (LogEntry lvl msg ts) =
  let prefix = "[" <> ts <> "] "
  in case lvl of
    LogNormal  -> [UIText (prefix <> msg)]
    LogInfo    -> [ColorText (prefix <> msg) 0.4 0.8 1.0]
    LogWarning -> [ColorText (prefix <> msg) 1.0 0.8 0.2]
    LogError   -> [ColorText (prefix <> msg) 1.0 0.3 0.3]

-- | Chat panel: message history + input field.
renderChat :: GUIState -> IO [UICmd]
renderChat gs = do
  writeIORef (gsChatUnread gs) 0   -- [CHAT-NEWS] on the screen
  messages <- readIORef (gsChatMessages gs)
  scrollBottom <- readIORef (gsChatScrollBottom gs)
  chatInput <- readIORef (gsChatInput gs)
  ih1001 <- realToFrac <$> rendererGetInputHeight 1001  -- #1b auto-grow input height (last frame)
  chatFilter <- readIORef (gsChatFilter gs)
  chatSearch <- readIORef (gsChatSearch gs)
  nameCacheMap <- readIORef (gsNameCache gs)
  showTs <- readIORef (gsShowTimestamps gs)
  scrollLocked <- readIORef (gsChatScrollLock gs)
  newSinceLock <- readIORef (gsChatNewSinceLock gs)
  let allMsgs = toList messages
      -- System messages (type 0) always pass through; other types filtered
      typeFiltered = if chatFilter == 0 then allMsgs
                     else filter (\cm -> cmChatType cm == 0 || cmChatType cm == chatFilter) allMsgs
      needle = T.toLower chatSearch
      filtered = if T.null needle then typeFiltered
                 else filter (\cm -> T.isInfixOf needle (T.toLower (cmMessage cm))
                                  || T.isInfixOf needle (T.toLower (cmFrom cm))) typeFiltered
      -- Limit to last 100 messages to reduce UICmd count (ImGui processes all, even clipped)
      -- resolveAgentLinks runs HERE, before any rendering, so the raw
      -- secondlife:///app/agent/<uuid> URI never reaches renderTextWithURLs and never
      -- becomes a widget. That is what removes the giant blue button, the off-screen
      -- push, AND the duplicate-ImGui-ID overlay in one move (yeuph 2026-08-02).
      msgs = map (\cm -> cm { cmMessage = resolveAgentLinks nameCacheMap (cmMessage cm) })
                 (drop (max 0 (length filtered - 100)) filtered)
      -- Use index for clickable name buttons (IDs 10000-10199)
      -- Group consecutive messages from the same sender for cleaner display
      chatRows = rowsOrNoMatches chatSearch (null filtered) (renderGroupedChat showTs 0 Nothing msgs)
      scrollCmd = if scrollBottom && not scrollLocked then [SetScrollY 999999.0] else []
      -- Per-frame auto-follow (yeuph 2026-09-13). The one-shot above only fires on
      -- the frame a message lands; this keeps the pane pinned across relayout,
      -- font/scale changes and the auto-grow input resizing the child. The LOCK
      -- button stays authoritative: locked means locked.
      followCmd = if scrollLocked then [] else [ScrollFollowBottom]
      fBtn bid label fval =
        if chatFilter == fval
           then ColorButton bid label 0.15 0.55 0.15
           else Button bid label
      lockLabel = if scrollLocked
                  then if newSinceLock > 0
                       then "LOCKED(" <> T.pack (show newSinceLock) <> ")"
                       else "LOCKED"
                  else "Follow"
      filterBtns = [ ButtonStrip 4, fBtn 7040 "All" 0
                   , SameLine, fBtn 7041 "Say" 1
                   , SameLine, fBtn 7042 "Shout" 2
                   , SameLine, fBtn 7043 "Whisper" 3
                   , SameLine
                   , ColorText (T.pack $ " (" ++ show (length msgs) ++ ")") 0.5 0.5 0.5
                   , SameLine, Button 7006 "Clear"
                   , SameLine, Button 7051 "Copy"
                   , Tooltip "Copy visible chat to clipboard"
                   , SameLine
                   ] ++ (if scrollLocked
                         then [ColorButton 7049 lockLabel 0.6 0.4 0.1
                              , Tooltip "Scroll locked — click to jump to bottom"]
                         else [Button 7049 lockLabel
                              , Tooltip "Click to lock scroll (stop auto-scrolling on new messages)"])
  chatCmds <- numberLinks gs chatRows
  -- Sender per visible row, so the name-button id (an index into THIS window)
  -- resolves against the same list the render used. See gsRenderedChatSenders.
  -- One entry per element of msgs, in order, built by the SAME pass that feeds
  -- renderGroupedChat msgs -- so button index i is row i is entry i.
  --
  -- ⚠ Must apply liftRelaySpeaker, exactly as renderChatMsg does. Storing the RAW
  -- cmFrom recorded "." for every relay line while the BUTTON showed "Resident E",
  -- so the click looked up "." among nearby avatars, found nothing, and did
  -- nothing at all -- silently, because the miss only logs to the in-viewer
  -- console (yeuph 2026-08-02: "clicking on the button ... doesn't seem to be
  -- doing anything at all"). What the button SAYS and what the click RESOLVES
  -- must be produced by the same function.
  --
  -- The UUID rides along so the click can resolve by key. It is dropped on any
  -- row where the lift CHANGED the name: on a relay line the key belongs to the
  -- relay object, not to the person whose name is on the button, and focusing
  -- the object would be a new and worse kind of wrong. Keep the key only while
  -- it still describes the name being shown.
  writeIORef (gsRenderedChatSenders gs)
    (map (\cm -> let lifted = fst (liftRelaySpeaker (cmFrom cm) (replaceEmoji (cmMessage cm)))
                 in (lifted, if lifted == cmFrom cm then cmSource cm else "")) msgs)
  writeIORef (gsChatScrollBottom gs) False
  scale <- readIORef (gsUiScale gs)
  let (cx, cy) = panelCascadePos 2002
  return $ [ SetWindowPos cx cy ]
        ++ chatWindowSize scale (600, 400) (380, 320)
        ++ [ PanelSpec.panelWindowCommand "Chat" ]
        ++ filterBtns
        ++ [ filterBoxCmd 3008
           , BeginChildSpaced "##chat_scroll" 0 (negate (max (46 * scale) (ih1001 + 12))) False 0.5 ]  -- Half leading, including wrapped lines; shrink as input grows.
        ++ chatCmds
        ++ [UIText " "]  -- bottom padding (yeuph 2026-09-13: descenders were clipped by the pane edge)
        ++ scrollCmd
        ++ followCmd
        ++ [ EndChild
           , Separator
           , InputTextChat 1001 chatInput 4  -- #1b auto-grow (up to 4 rows)
           , SameLine, Button 7046 "\x1F604"
           , Tooltip "Emoji picker"
           , EndWindow ]

renderChatMsg :: Bool -> Int -> ChatMessage -> [UICmd]
renderChatMsg showTs idx cm =
  let timeP = if showTs then "[" <> cmTime cm <> "] " else ""
      -- Chat type badge with distinct colors
      typeBadge = case cmChatType cm of
        2 -> [ColorText (timeP <> "SHOUT ") 1.0 0.5 0.2, SameLine]
        3 -> [ColorText (timeP <> "whisper ") 0.5 0.5 0.7, SameLine]
        0 -> [ColorText (timeP <> "* ") 0.4 0.6 0.4, SameLine]
        _ -> if T.null timeP then [] else [ColorText timeP 0.35 0.35 0.40, SameLine]
      msg0 = replaceEmoji (cmMessage cm)
      -- RELAY SPEAKER LIFT (yeuph 2026-08-02). Parcel-relay objects are named with
      -- punctuation ("." is the common one) and put the REAL speaker at the front of
      -- the body, so a row read ". >> Resident E: Sam, welcome back!" -- two
      -- name-looking things, and only the second is the person talking. His fix, and
      -- it is the right one: keep the button (he wants click-to-orbit on it later),
      -- put the ACTUAL name in it, and drop the ">>". So we lift the embedded speaker
      -- out of the body and into the sender slot. Only ever applied when the sender
      -- carries no alphanumerics at all, so real avatar and object names are untouched.
      (from, msg) = liftRelaySpeaker (cmFrom cm) msg0
      isAction = T.isPrefixOf "/me " msg || msg == "/me"
      isSelf = from == "(me)" || from == "[Help]" || T.null from
      -- Still nothing usable to label the button with (relay line with no embedded
      -- "Name: " prefix) -- emit no button rather than a button reading ".".
      isNoiseName = not (T.any isAlphaNum from)
      -- Exact GothGirl accent yellow (overlay_system.cpp, theme 2 accent).
      -- Keep both click actions on names, with no button plate in any state.
      nameCmd = let btnId = fromIntegral (W.chatNameId idx) :: Word32  -- B1: idx mod 100 (was mod 200), off nearby-mute 10100-10199
                in if isSelf
                   then [ColorText (from <> ": ") 0.900 0.700 0.300]
                   else if isNoiseName
                   then []
                   else [TextButton btnId (from <> "##c" <> T.pack (show idx)) 0.900 0.700 0.300]
      -- #3 (2026-09-12): tint system/notification rows in the GENERAL chat window
      -- ONLY (renderIMMsg/renderGCMsg untouched, per owner). A row is system/
      -- notification when it is chat-type 0 (the "* " class) AND its sender is a
      -- bracketed tag ([Friends], [System], [Alert], [WATCH], ...) rather than a
      -- real avatar; real avatar say/shout (type 1/2/3) always renders default.
      -- Owner tunes the palette by eye.
      isBracketTag t = not (T.null t) && T.head t == '['
      isSysRow       = cmChatType cm == 0 && isBracketTag from
      sysColor       = let low = T.toLower from in
                       if T.isInfixOf "region" low then (0.40, 0.90, 0.45)      -- #11: teleport-arrival divider ([Region]): clear green
                       else if T.isInfixOf "friend" low then (0.55, 0.85, 0.55)      -- online/offline: soft green
                       else if T.isInfixOf "object" low then (0.45, 0.78, 0.78) -- object: muted teal
                       else (0.95, 0.78, 0.42)                                   -- system/alert/watch/other: soft amber
      sysBody = let (br, bg, bb) = sysColor
                in [SameLine, ColorText msg br bg bb]   -- whole: cmdsToRaws carries > 127 B
      bodyCmds = if isSysRow then sysBody else renderTextWithURLs msg
  in if isAction
     then
       let actionText = if T.length msg > 4 then T.drop 4 msg else ""
       in typeBadge ++
           [ ColorText ("* " <> from <> " ") 0.900 0.700 0.300
          ] ++ renderTextWithURLs actionText
     -- Body stays BESIDE the name button (SameLine kept); the hanging outdent in
     -- UITextHang is what sends wrapped lines back to the left margin, so no
     -- vertical space is wasted on a line of its own.
     else typeBadge ++ nameCmd ++ bodyCmds

-- | Render chat messages with grouping: consecutive messages from the same sender
-- show the name only on the first message, with continuation messages showing
-- just a dim continuation marker. This produces a modern chat-app feel.
renderGroupedChat :: Bool -> Int -> Maybe Text -> [ChatMessage] -> [UICmd]
renderGroupedChat _ _ _ [] = []
renderGroupedChat showTs idx prevSender (cm:rest) =
  let sender = cmFrom cm
      isContinuation = prevSender == Just sender
                     && sender /= ""
                     && sender /= "(me)"  -- always show "(me)" sender
                     && cmChatType cm == 1  -- only group normal say messages
      -- Continuation: skip the name, show a dim dot + message
      contCmds =
        let msg = replaceEmoji (cmMessage cm)
            isAction = T.isPrefixOf "/me " msg || msg == "/me"
            timeP = if showTs then "[" <> cmTime cm <> "] " else ""
        in if isAction
           then renderChatMsg showTs idx cm  -- always render /me fully
           else (if T.null timeP then [] else [ColorText timeP 0.30 0.30 0.35, SameLine])
                ++ renderTextWithURLs msg
      thisCmds = if isContinuation then contCmds else renderChatMsg showTs idx cm
  in thisCmds ++ renderGroupedChat showTs (idx + 1) (Just sender) rest

-- | Chat overlay: compact semi-transparent chat bar at the bottom of the screen.
-- Shows the last N messages in a slim window with an input field.
-- Independent of the full Chat panel — can be used alongside or instead.
renderChatOverlay :: GUIState -> Float -> Float -> IO [UICmd]
renderChatOverlay gs winW winH = do
  enabled <- readIORef (gsChatOverlay gs)
  uiScale <- (1.5 *) <$> readIORef (gsUiScale gs)  -- #10 effective UI scale
  if not enabled then return []
  else do
    writeIORef (gsChatUnread gs) 0   -- [CHAT-NEWS] on the screen
    messages <- readIORef (gsChatMessages gs)
    scrollBottom <- readIORef (gsChatScrollBottom gs)
    scrollLocked <- readIORef (gsChatScrollLock gs)
    chatInput <- readIORef (gsChatInput gs)
    maxLines <- readIORef (gsChatOverlayLines gs)
    showTs <- readIORef (gsShowTimestamps gs)
    nameCacheMap <- readIORef (gsNameCache gs)
    let allMsgs = toList messages
        -- Take the last N messages. A link to a person becomes the name first, as in the Chat window: relay objects write
        -- one in every line, and each would be a wide blue button.
        recentMsgs = map (\cm -> cm { cmMessage = resolveAgentLinks nameCacheMap (cmMessage cm) })
                         (drop (max 0 (length allMsgs - maxLines)) allMsgs)
        -- Group consecutive messages from the same sender
        grouped = groupConsecutive recentMsgs
        chatRows = concatMap (renderOverlayGroup showTs) grouped
        -- Position: full width, above the favorites bar and toolbar
        -- Toolbar is at winH - 56, favorites at winH - 82
        -- Overlay sits above those
        barH = fromIntegral maxLines * (18 * panelGeometryScale) + 52 * panelGeometryScale
        barY = winH - 48 * panelGeometryScale - barH
        scrollCmd = if scrollBottom then [SetScrollY 999999.0] else []
        followCmd = if scrollLocked then [] else [ScrollFollowBottom]
    chatCmds <- numberLinks gs chatRows
    return $ [ SetWindowPosAlways 0 barY
             , SetWindowSizeAlways winW barH
             , PanelSpec.panelWindowCommand "ChatOverlay"
             -- Dark semi-transparent background bar
             , DrawRectFilled 0 0 winW barH 0.08 0.08 0.12
             , BeginChildSpaced "##ovl_msgs" 0 (barH - 46 * uiScale) False 0.5
             ] ++ chatCmds ++ [UIText " "] ++ scrollCmd ++ followCmd ++
             [ EndChild
             , InputTextChat 1002 chatInput 0
             , SameLine, ColorText ("/overlay to toggle" ) 0.3 0.3 0.4
             , EndWindow
             ]

-- | Group consecutive messages from the same sender.
-- Returns [(senderName, [messages])].
groupConsecutive :: [ChatMessage] -> [(Text, [ChatMessage])]
groupConsecutive [] = []
groupConsecutive (m:ms) = go (cmFrom m) [m] ms
  where
    go sender acc [] = [(sender, reverse acc)]
    go sender acc (x:xs)
      | cmFrom x == sender = go sender (x:acc) xs
      | otherwise          = (sender, reverse acc) : go (cmFrom x) [x] xs

-- | Render a group of messages from the same sender in overlay compact format.
-- First message shows the sender name; subsequent messages are indented.
renderOverlayGroup :: Bool -> (Text, [ChatMessage]) -> [UICmd]
renderOverlayGroup showTs (sender, msgs) = case msgs of
  []    -> []
  (first:rest) ->
    let renderFirst cm =
          let msg = replaceEmoji (cmMessage cm)
              isAction = T.isPrefixOf "/me " msg || msg == "/me"
              timeP = if showTs then "[" <> cmTime cm <> "] " else ""
          in if isAction
             then let actionText = if T.length msg > 4 then T.drop 4 msg else ""
                  in [ ColorText timeP 0.3 0.3 0.4
                     , SameLine
                     , ColorText ("* " <> sender <> " " <> actionText) 0.8 0.6 1.0
                     ]
             else [ ColorText timeP 0.3 0.3 0.4
                  , SameLine
                  , ColorText (sender <> ": ") 0.5 0.7 1.0
                  ] ++ body msg 0.85
        renderCont cm =
          let msg = replaceEmoji (cmMessage cm)
              timeP = if showTs then "[" <> cmTime cm <> "] " else ""
              isAction = T.isPrefixOf "/me " msg || msg == "/me"
          in if isAction
             then let actionText = if T.length msg > 4 then T.drop 4 msg else ""
                  in [ ColorText (timeP <> "  * " <> sender <> " " <> actionText) 0.8 0.6 1.0 ]
             else ColorText (timeP <> "  ") 0.3 0.3 0.4 : body msg 0.75
        -- [LINE-START] A link is a button here too, as in the Chat window.
        body msg grey
          | null [ () | ColorButton{} <- parts ] = [SameLine, ColorText msg grey grey grey]
          | otherwise                            = parts
          where parts = renderTextWithURLs msg
    in renderFirst first ++ concatMap renderCont rest

-- | Friends panel: online/offline groups with search filter.
renderFriends :: GUIState -> IO [UICmd]
renderFriends gs = do
  friends <- readIORef (gsFriends gs)
  searchText <- readIORef (gsFriendsSearch gs)
  onlineOnly <- readIORef (gsFriendsOnlineOnly gs)
  notesMap <- readIORef (gsFriendNotes gs)
  -- A8 (alpha): a Remove clicked once in the last 5 s shows "Sure? Remove" on that row.
  removeArm <- readIORef (gsFriendRemoveArm gs)
  nowFr <- getCurrentTime
  let armedUuid = case removeArm of
        Just (u, t) | diffUTCTime nowFr t <= 5 -> Just u
        _ -> Nothing
  slots <- guiFriendSlots gs (map fst (friendsRenderOrder friends searchText onlineOnly))
  let -- H13: derive the row order from friendsRenderOrder so the friend-action
      -- handlers (which now use the SAME helper) index the identical filtered list.
      allFriends = Map.toList friends
      combined = friendsRenderOrder friends searchText onlineOnly
      (onlineAll, offlineAll) = span (fiOnline . snd) combined
      -- Rows drawn at once. Each button carries its person (WidgetIds.friendButton), so the cap only limits the length.
      maxFriendRows = 99 :: Int
      online = take maxFriendRows onlineAll
      offline = take (max 0 (maxFriendRows - length online)) offlineAll
      filterLabel = if onlineOnly then "[Online]" else "All"
  let (fx, fy) = panelCascadePos 2003
  -- S3 (2026-11-04): a declared size (it had none: ImGui's auto-fit opened it narrow and the layout file
  -- kept that) and a minimum of 0.75x it, so a narrow size already saved grows and a wider one stands.
  return $ [ SetWindowPos fx fy, SetWindowSize 360 420, SetWindowMinSize 270 315
           , PanelSpec.panelWindowCommand "Friends"
           , filterBoxCmd 3003
           , SameLine
           , Button (fromIntegral W.friendsOnlineToggle) filterLabel
           , Tooltip "Toggle online-only filter"
           , SameLine
           , UIText (T.pack $ show (length onlineAll + length offlineAll) ++ "/" ++ show (length allFriends))
           , BeginChild "##friends_scroll" 0 0 False ]
        ++ [ ColorText (T.pack $ "Online (" ++ show (length online) ++ ")") 0.2 1.0 0.2
           , Separator
           ]
        ++ concatMap (renderFriend5 notesMap armedUuid slots) online
        ++ (if onlineOnly then []
            else [ Separator
                 , ColorText (T.pack $ "Offline (" ++ show (length offline) ++ ")") 0.5 0.5 0.5
                 , Separator
                 ]
              ++ concatMap (renderFriend5 notesMap armedUuid slots) offline)
        -- S3 GUI review 5 (2026-11-05): no friends = a grey hint, not an empty well (Worn's "(nothing worn)" style).
        ++ (if null allFriends then [ColorText "(no friends yet)" 0.4 0.4 0.4] else [])
        ++ rowsOrNoMatches searchText (null combined && not (null allFriends)) []   -- [INVSEARCH] F3
        ++ [ EndChild, EndWindow ]

-- | [RIGHTS] What the letters beside a friend's name mean, and whose side is whose.  A tooltip holds 127 bytes.
friendRightsHint :: Text
friendRightsHint = "M = may see on the map, E = may edit objects\nLeft: they let you, right: you let them\nChange it in chat: /mapright, /editright"

-- | Render the friends table with 6 columns (add Remove column).
renderFriend5 :: Map.Map String Text -> Maybe String -> Map.Map String Int -> (String, FriendInfo) -> [UICmd]
renderFriend5 notesMap armedUuid slots (uuid, fi) =
  let name = if T.null (fiName fi) then "(loading...)" else fiName fi
      color = if fiOnline fi then (0.8, 1.0, 0.8) else (0.5, 0.5, 0.5)
      (r, g, b) = color
      -- Compact rights indicator
      rGiven = fiRightsGiven fi
      rHas = fiRightsHas fi
      letters rights = (if rights .&. friendRightCanSeeMap /= 0 then "M" else ".")
                    ++ (if rights .&. friendRightCanModifyObjects /= 0 then "E" else ".")
      rightsStr = letters rHas ++ "/" ++ letters rGiven
      noteText = Map.findWithDefault T.empty uuid notesMap
      noteMark = if T.null noteText then "" else " *"
      -- Owner 09-27: names stay whole (a name breaks only BETWEEN words, never inside one) and the
      -- button spacing no longer grows with the window. The old 6-column table stretched every column
      -- equally (name squeezed to 1/6, buttons drifting apart). Now: the label word by word as atomic
      -- tokens, then wrap-aware buttons packed at the normal item spacing; a row flows onto a second line
      -- only when the panel is too narrow. Ids and labels carry the person's slot, never the row.
      word w = ColorTextAtomic w r g b
      nameCmds = intercalate [SameLine] ([ [word w] | w <- T.words name ] ++ [[word (T.pack rightsStr), Tooltip friendRightsHint]]
                                         ++ [ [word w] | w <- T.words noteMark ])
      slot = Map.findWithDefault 0 uuid slots   -- every row drawn has one (guiFriendSlots above)
      sfx = "##fr" <> T.pack (show slot)
      btn act lbl = ButtonWrap (fromIntegral (W.friendButton slot act)) (lbl <> sfx)
  in nameCmds ++
     [ SameLine, btn W.FriendIM "IM"
     , SameLine, btn W.FriendProfile "Profile"
     , SameLine, btn W.FriendRequestTP "Request TP"
     , SameLine, btn W.FriendOfferTP "Offer TP"
     , SameLine, btn W.FriendRemove (if armedUuid == Just uuid then "Sure? Remove " <> name else "Remove")
     , Tooltip (if armedUuid == Just uuid
                  then "Click again within 5 seconds to end this friendship"
                  else "Remove this friend (asks once more)")
     ]

-- | Nearby panel: avatars sorted by distance, "you" highlighted.
renderNearby :: GUIState -> IO [UICmd]
renderNearby gs = do
  avatars <- readIORef (gsNearby gs)
  youIdx <- readIORef (gsNearbyYouIdx gs)
  searchText <- readIORef (gsNearbySearch gs)
  mutedSet <- readIORef (gsMuted gs)
  sortMode <- readIORef (gsNearbySortMode gs)
  notesMap <- readIORef (gsFriendNotes gs)
  watchSet <- readIORef (gsWatchlist gs)
  let needle = T.toLower searchText
      myPos = if youIdx >= 0 && youIdx < length avatars
              then let a = avatars !! youIdx in Just (naX a, naY a, naZ a)
              else Nothing
      withDist = [ (i, av, dist)
                 | (i, av) <- zip [0..] avatars
                 , let dist = case myPos of
                         Just (mx, my, mz) ->
                           let dx = naX av - mx; dy = naY av - my; dz = naZ av - mz
                           in sqrt (dx*dx + dy*dy + dz*dz)
                         Nothing -> 0
                 , T.null needle || T.isInfixOf needle (T.toLower (naName av))
                 ]
      sorted = case sortMode of
        1 -> sortBy (comparing (\(_,av,_) -> T.toLower (naName av))) withDist
        _ -> sortBy (comparing (\(_,_,d) -> d)) withDist
      -- A9: the first 100 rows of the sorted, searched list are shown, whatever their index in
      -- gsNearby. Each row's buttons are numbered by its DISPLAY row (0-99), so the ids stay in their
      -- 100-wide bands (an index >= 100 used to leave them: TP -> a friend's Remove, ...). The alpha
      -- stopgap dropped every avatar with index >= 100 instead, near ones too (Envy's r3 READ,
      -- follow-up 1). gsNearbyRows maps the rows back for the clicks (EventHandlers
      -- nearbyAvatarAtRow). The band counts below still see everyone.
      shown = take 100 sorted
      avCmds = concat (zipWith (renderAvatar youIdx mutedSet notesMap watchSet) [0 ..] shown)
      -- Distance band counts (excluding self)
      others = [(d :: Float) | (i, _, d) <- withDist, i /= youIdx]
      closeCount = length [d | d <- others, d <= 20]
      nearCount  = length [d | d <- others, d > 20 && d <= 50]
      farCount   = length [d | d <- others, d > 50]
      bandSummary = if null others then ""
                    else T.pack $ " [" ++ show closeCount ++ " close / "
                                ++ show nearCount ++ " near / "
                                ++ show farCount ++ " far]"
      sortLabel = if sortMode == 1 then "Sort:Name" else "Sort:Dist"
  writeIORef (gsNearbyRows gs) [naUUID av | (_, av, _) <- shown]
  let (nx, ny) = panelCascadePos 2004
  return $ [ SetWindowPos nx ny, PanelSpec.panelWindowCommand "Nearby"
           , filterBoxCmd 3004
           , SameLine
           , Button 3005 sortLabel
           , Tooltip "Toggle sort: Distance / Name"
           , SameLine
           , UIText (T.pack (show (length sorted) ++ "/" ++ show (length avatars)) <> bandSummary)
           , Separator
           , BeginChild "##nearby_scroll" 0 0 False
           , TableBegin 0 "##nearby_tbl" 3
           , TableNextCol, ColorText "Name" 0.6 0.6 0.6
           , TableNextCol, ColorText "Dist" 0.6 0.6 0.6
           , TableNextCol, ColorText "" 0.6 0.6 0.6
           ]
        ++ avCmds
        ++ [ TableEnd ]
        ++ rowsOrNoMatches searchText (null sorted && not (null avatars)) []   -- [INVSEARCH] F3
        ++ [ EndChild, EndWindow ]

-- | One Nearby row. @row@ = display row (numbers the buttons), @idx@ = index in gsNearby (the
-- "you" check and the ImGui labels, which stay with the avatar while the list order holds).
renderAvatar :: Int -> Set.Set String -> Map.Map String Text -> Set.Set String -> Int -> (Int, NearbyAvatar, Float) -> [UICmd]
renderAvatar youIdx mutedSet notesMap watchSet row (idx, av, dist) =
  let name = if T.null (naName av) then "(unknown)" else naName av
      isYou = idx == youIdx
      uuidStr = T.unpack (naUUID av)
      isMuted = Set.member uuidStr mutedSet
      isWatched = Set.member uuidStr watchSet
      -- Distance-based color gradient: green(0m) → white(20m) → yellow(50m) → grey(100m+)
      -- Muted avatars shown in dim red, watched avatars in cyan
      (r, g, b) = if isMuted then (0.5, 0.3, 0.3)
                  else if isYou then (0.4, 1.0, 0.4)
                  else if isWatched then (0.3, 0.9, 1.0)  -- watched: bright cyan
                  else if dist < 10  then (0.7, 1.0, 0.7)  -- close: light green
                  else if dist < 30  then (1.0, 1.0, 1.0)  -- near: white
                  else if dist < 60  then (1.0, 0.9, 0.5)  -- mid: warm yellow
                  else if dist < 100 then (0.8, 0.7, 0.5)  -- far: muted
                  else (0.5, 0.5, 0.5)                      -- very far: grey
      altStr = T.pack $ "Alt: " ++ show (round (naZ av) :: Int) ++ "m"
      distStr = if isYou then "(you)"
                else T.pack (show (round dist :: Int) ++ "m")
      muteBadge = if isMuted then [SameLine, ColorText " [X]" 0.6 0.2 0.2] else []
      muteLabel = if isMuted then "Unmute" else "Mute"
      btns = if not isYou
             then [ Button (9200 + fromIntegral row) ("IM##nb" <> T.pack (show idx))
                  , SameLine, Button (9300 + fromIntegral row) ("P##nb" <> T.pack (show idx))
                  , SameLine, Button (9800 + fromIntegral row) ("TP##nb" <> T.pack (show idx))
                  , SameLine, Button (10100 + fromIntegral row) (muteLabel <> "##nb" <> T.pack (show idx))]
             else []
      -- Per-avatar note from friend notes
      noteText = Map.findWithDefault T.empty uuidStr notesMap
      noteLine = if T.null noteText then "" else "\nNote: " <> noteText
      watchLine = if isWatched then "\n[Watched]" else ""
      -- Make the avatar name a clickable button to focus camera
      noteBadge = if T.null noteText then [] else [SameLine, ColorText " *" 0.5 0.7 1.0]
      watchBadge = if isWatched then [SameLine, ColorText " [W]" 0.3 0.9 1.0] else []
      nameCmd = if not isYou
                then [Button (9600 + fromIntegral row) (name <> "##nbn" <> T.pack (show idx))
                     , Tooltip ("Click to focus camera" <> watchLine <> noteLine)]
                     ++ muteBadge ++ watchBadge ++ noteBadge
                else [ColorText name r g b] ++ (if T.null noteLine then [] else [Tooltip noteLine])
  in [ TableNextCol ] ++ nameCmd ++
     [ TableNextCol, ColorText distStr r g b, Tooltip altStr
     , TableNextCol ] ++ btns

-- | Groups panel: list user's groups with "Chat" button, search filter, table layout.
renderGroups :: GUIState -> IO [UICmd]
renderGroups gs = do
  groups <- readIORef (gsGroups gs)
  searchText <- readIORef (gsGroupsSearch gs)
  notices <- readIORef (gsGroupNotices gs)
  membersMap <- readIORef (gsGroupMembers gs)
  loadingGid <- readIORef (gsGroupMembersLoading gs)
  imSessions <- readIORef (gsIMSessions gs)
  pendingLeave <- readIORef (gsGroupLeaveConfirm gs)
  noticeBodies <- readIORef (gsNoticeBodies gs)
  let filtered = groupsRenderOrder groups searchText
      -- Count unread group IMs per group
      groupUnread gid = sum [isUnread s | (k, s) <- Map.toList imSessions
                            , isGroup s
                            , uuidToString (LLUUID k) == gid]
      groupCmds = concatMap renderGroup (zip [0..] (take W.groupRowSpan filtered))
      renderGroup (idx, gi) =
        let chatBtnId = fromIntegral W.groupChatBase + (idx :: Word32)
            activeBtnId = fromIntegral W.groupActiveBase + idx
            leaveBtnId = fromIntegral W.groupLeaveBase + idx
            membersBtnId = fromIntegral W.groupMembersBase + idx
            infoBtnId = fromIntegral W.groupInfoBase + idx
            name = T.pack (giName gi)
            title = if null (giTitle gi) then "" else T.pack (giTitle gi)
            idxStr = T.pack (show idx)
            unread = groupUnread (giGroupId gi)
            unreadBadge = if unread > 0
                          then [SameLine, ColorText (" (" <> T.pack (show unread) <> ")") 1.0 0.5 0.2]
                          else []
        in [ TableNextCol, UIText name
           ] ++ unreadBadge ++
           [ TableNextCol, ColorText title 0.5 0.7 1.0
           -- Owner 09-27 ("leave group from the Groups panel"): Leave was the LAST of five buttons in
           -- one stretched cell and clipped off the right edge; the row now wraps instead of clipping,
           -- and Leave asks first (leaveConfirmCmds above the table).
           , TableNextCol, ButtonWrap chatBtnId ("Chat##gr" <> idxStr)
           , SameLine, ButtonWrap infoBtnId ("Info##gr" <> idxStr)
           , SameLine, ButtonWrap membersBtnId ("Members##gr" <> idxStr)
           , SameLine, ButtonWrap activeBtnId ("Active##gr" <> idxStr)
           , SameLine, ButtonWrap leaveBtnId ("Leave...##gr" <> idxStr)
           , Tooltip "Leave this group (asks to confirm)"
           ]
      -- Leave confirm (owner 09-27): 16261 = Yes, leave; 16262 = Cancel (16200-16299 has no range handler;
      -- 10396/10397 would be swallowed by the Active 10300-10399 range) (handlers in EventHandlers).
      leaveConfirmCmds = case pendingLeave of
        Just gid | Just gi <- find (\g -> giGroupId g == gid) groups ->
          [ ColorText ("Leave \"" <> T.pack (giName gi) <> "\"?") 1.0 0.6 0.4
          , ColorText "  You lose your title here; a closed group needs a new invitation to rejoin." 0.6 0.6 0.6
          , ColorButton 16261 "Yes, leave" 0.7 0.2 0.2
          , SameLine, Button 16262 "Cancel##grleave"
          , Separator ]
        _ -> []
      noticeCount = Seq.length notices
      noticeBadge = if noticeCount > 0
                    then " (" <> T.pack (show noticeCount) <> ")"
                    else ""
      -- Render notices list (newest first)
      noticeList = toList (Seq.reverse notices)
      -- "Read" (BoxName-A 10-24): the list reply carries no text. A row with a notice id, no text and
      -- never asked for gets a button that sends GroupNoticeRequest once (EventHandlers); the text
      -- lands via IM dialog 37. Once asked, the button goes and the row stays as it is until text comes.
      canRead gn = BS.length (gnNoticeId gn) == 16 && T.null (gnBody gn)
                   && not (Set.member (gnNoticeId gn) (GNB.nbSent noticeBodies))
      readRows = take W.noticeReadSpan
                   (dedupe Set.empty [ (gnNoticeId gn, gnSubject gn) | gn <- noticeList, canRead gn ])
      dedupe _ [] = []
      dedupe seen (r@(k, _) : rs)
        | Set.member k seen = dedupe seen rs
        | otherwise         = r : dedupe (Set.insert k seen) rs
      readSlot = Map.fromList (zip (map fst readRows) [0 :: Int ..])
      readBtn gn = case Map.lookup (gnNoticeId gn) readSlot of
        Just slot | canRead gn ->
          [ SameLine, Button (fromIntegral (W.noticeRead slot)) ("Read##gnr" <> T.pack (show slot))
          , Tooltip "Show this notice's text" ]
        _ -> []
      noticeCmds = concatMap (\(idx, gn) ->
        let i = idx :: Int
        in (if T.null (gnTime gn) then [] else [ ColorText ("[" <> gnTime gn <> "] ") 0.4 0.4 0.4, SameLine ]) ++
           [ ColorText (gnGroupName gn) 0.5 0.7 1.0
           , SameLine
           ] ++ uiTextFull (" - " <> gnSubject gn)
           ++ [ ColorText ("  from " <> gnSender gn) 0.5 0.5 0.5
           ] ++ readBtn gn ++ if T.null (gnBody gn) then []
                -- The whole body: this list is the only place a received notice is
                -- shown, and one item keeps only 127 bytes (T.take 120 counted chars).
                else uiTextFullWith (\c -> ColorText c 0.6 0.6 0.6) ("  " <> gnBody gn)
           ++ [Separator | i < noticeCount - 1]
        ) (zip [0..] noticeList)
      -- Members tab: build flat sorted list for button indexing
      memberSort a b = compare (not (gmiIsOnline a)) (not (gmiIsOnline b))
                    <> compare (gmiName a) (gmiName b)
      allSortedMembers = concatMap (\(_gid, members) -> sortBy memberSort members) (Map.toList membersMap)
      flatLookup = [(gmiAgentId gmi, gmiName gmi) | gmi <- allSortedMembers]
  -- Write flat list for EventHandlers button lookup
  writeIORef (gsGroupMembersFlat gs) flatLookup
  writeIORef (gsGroupNoticeRowIds gs) readRows
  let allMembersCmds = if null allSortedMembers
        then case loadingGid of
          Just _ -> [ColorText "Loading members..." 0.5 0.5 0.5]
          Nothing | not (Map.null membersMap) -> [ColorText "No members to show." 0.5 0.5 0.5]
          Nothing -> [ColorText "Click \"Members\" on a group to load its member list." 0.5 0.5 0.5]
        else concatMap (\(idx, gmi) ->
          let gIdx = fromIntegral idx :: Word32
              btnIdIM = 20100 + gIdx
              btnIdProfile = 20200 + gIdx
              nameColor = if gmiIsOnline gmi then (0.3, 1.0, 0.3) else (0.6, 0.6, 0.6)
              (nR, nG, nB) = nameColor
              ownerTag = if gmiIsOwner gmi then " [Owner]" else ""
              titleTag = if T.null (gmiTitle gmi) then "" else " - " <> gmiTitle gmi
          in [ ColorText (gmiName gmi <> ownerTag <> titleTag) nR nG nB
             , SameLine, Button btnIdIM ("IM##gm" <> T.pack (show gIdx))
             , SameLine, Button btnIdProfile ("Profile##gm" <> T.pack (show gIdx))
             ]
          ) (zip [0 :: Int ..] (take W.groupMemberSpan allSortedMembers))
          ++ (if length allSortedMembers > W.groupMemberSpan
                then [ColorText ("(the first " <> T.pack (show W.groupMemberSpan) <> " are shown)") 0.5 0.5 0.5]
                else [])
  let totalGroupUnread = sum [groupUnread (giGroupId gi) | gi <- groups]
      groupsTabLabel = if totalGroupUnread > 0
                       then "Groups(" <> T.pack (show totalGroupUnread) <> ")"
                       else "Groups"
  let (gx, gy) = panelCascadePos 2012
  -- S3 (2026-11-04): declared size + a 0.75x minimum (see renderFriends).
  return $ [ SetWindowPos gx gy, SetWindowSize 380 420, SetWindowMinSize 285 315
           , PanelSpec.panelWindowCommand "Groups"
           , TabBarBegin 9450 "##groups_tabs"
           -- Groups tab
           , TabItem 9451 groupsTabLabel False  -- selected=False so ImGui owns click-switching (was True = re-pinned every frame)
           , filterBoxCmd 3005
           , SameLine
           , UIText (T.pack $ show (length filtered) ++ "/" ++ show (length groups))
           , Separator
           ]
        ++ leaveConfirmCmds
        ++ [ BeginChild "##groups_scroll" 0 0 False ]
        ++ (if null groups
              -- An empty TABLE reads as "broken panel" — say why it is empty.
              then [ ColorText "No groups received yet" 0.5 0.5 0.5 ]
              else [ TableBegin 0 "##groups_tbl" 3
                   , TableNextCol, ColorText "Name" 0.6 0.6 0.6
                   , TableNextCol, ColorText "Title" 0.6 0.6 0.6
                   , TableNextCol, ColorText "" 0.6 0.6 0.6
                   ] ++ groupCmds ++ [ TableEnd ]
                   ++ rowsOrNoMatches searchText (null filtered) [])   -- [INVSEARCH] F3
        ++ [ EndChild
           , TabItemEnd
           -- Notices tab
           , TabItem 9452 ("Notices" <> noticeBadge) False
           , Button 9454 "Refresh Notices"
           , SameLine
           , ColorText (T.pack (show noticeCount <> " notices")) 0.5 0.5 0.5
           , SameLine
           , MainAction, Button 9455 "Send Notice"
           , Separator
           , BeginChild "##notices_scroll" 0 0 False
           ] ++ (if noticeCount == 0
                 then [ColorText "Click Refresh to load group notices" 0.5 0.5 0.5]
                 else noticeCmds)
        ++ [ EndChild, TabItemEnd
           -- Members tab
           , TabItem 9453 ("Members" <> if null allSortedMembers then ""
                           else " (" <> T.pack (show (length allSortedMembers)) <> ")") False
           , BeginChild "##members_scroll" 0 0 False
           ] ++ allMembersCmds
        ++ [ EndChild, TabItemEnd
           , TabBarEnd
           , EndWindow ]

-- | What the Send Notice window holds: subject and message. A box's live text; Enter empties a box after reporting it,
-- then the text is in the IORef.
noticeDraft :: GUIState -> IO (Text, Text)
noticeDraft gs = (,) <$> boxText 9462 (gsNoticeSubject gs) <*> boxText 9463 (gsNoticeBody gs)
  where boxText wid ref = getInputBuf wid >>= \s -> if null s then readIORef ref else pure (T.pack s)

-- | Why a notice can't go out: the grid takes 63 bytes of subject and 960 of message. It isn't cut to fit, because a
-- notice can't be taken back once the whole group has it.
noticeTooLong :: (Text, Text) -> Maybe Text
noticeTooLong (subject, body)
  | bytes subject > 63 = Just (over "subject" (bytes subject) 63)
  | bytes body > 960   = Just (over "message" (bytes body) 960)
  | otherwise          = Nothing
  where
    bytes = BS.length . TE.encodeUtf8
    over what n limit = "The " <> what <> " is too long: " <> tshowN n <> " of " <> tshowN (limit :: Int) <> ". Shorten it to send."
    tshowN = T.pack . show

-- | Send Group Notice dialog popup.
-- Button IDs: 9460 = Send, 9461 = Cancel; TextChanged 9462 = subject, 9463 = body
-- Group selection buttons: WidgetIds.groupNoticeToBase + index
renderSendNotice :: GUIState -> IO [UICmd]
renderSendNotice gs = do
  sending <- readIORef (gsNoticeSending gs)
  if not sending then return [] else do
    groups <- readIORef (gsGroups gs)
    subject <- readIORef (gsNoticeSubject gs)
    body <- readIORef (gsNoticeBody gs)
    tooLong <- noticeTooLong <$> noticeDraft gs
    let groupBtns = concatMap (\(idx, gi) ->
          let bid = fromIntegral (W.groupNoticeToBase + idx) :: Word32
              label = T.pack (giName gi) <> "##gn" <> T.pack (show idx)
          in [Button bid label]
          ) (zip [0 :: Int ..] (take W.groupRowSpan groups))
    return $ [ SetWindowPos 300 200
             , SetWindowSize 340 0
             , PanelSpec.panelWindowCommand "SendNotice"
             , ColorText "Select group:" 0.6 0.6 0.6
             , BeginChild "##gn_groups" 0 100 True
             ] ++ (if null groups
                   then [ColorText "(no groups)" 0.5 0.5 0.5]
                   else groupBtns)
          ++ [ EndChild
             , Separator
             , ColorText "Subject:" 0.6 0.6 0.6
             , InputText 9462 subject
             , ColorText "Message:" 0.6 0.6 0.6
             , InputText 9463 body
             ] ++ [ ColorText why 1.0 0.45 0.35 | Just why <- [tooLong] ]
          ++ [ Separator
             , Button 9461 "Cancel"
             , EndWindow
             ]

-- | Grant on a script's "take L$" request opens this; only its Yes grants (EventHandlers, WidgetIds.debitAskYes).
renderDebitAsk :: GUIState -> IO [UICmd]
renderDebitAsk gs = do
  mAsk <- readIORef (gsDebitAsk gs)
  now <- getMonotonicTime
  let yes = fromIntegral W.debitAskYes
  counts <- guiPayDrawn gs now [yes] [ (yes, debitWhat a) | Just a <- [mAsk] ]
  pure $ case mAsk of
    Nothing -> []
    Just a ->
      [ SetWindowPos 400 220
      , SetWindowSize 380 0
      , PanelSpec.panelWindowCommand "DebitAsk"
      , Button (fromIntegral W.debitAskCancel) "Cancel##debit"
      , Separator
      , UIText "Let this object take L$ from your account?"
      , UIText ("Owner: \"" <> daOwner a <> "\"")   -- first: an object's name wraps, and could hold a false "Owner:" line
      , UIText ("Object: \"" <> daObject a <> "\"")
      , UIText "It can then take any amount, at any time, without asking again."
      , costButton counts yes "Yes, let it take L$##debit"
      , EndWindow ]

-- | A button that costs L$: greyed until it counts ('guiPayDrawn').
{-# INLINE costButton #-}
costButton :: (Word32 -> Bool) -> Word32 -> Text -> UICmd
costButton counts i label = if counts i then Button i label else ButtonWaiting i label False

-- | The question a Join Group click opens (gsGroupJoinAsk). Joining charges the group's fee at once, so the fee is
-- on the button that spends it; the join itself is sent in EventHandlers (WidgetIds.groupJoinYes).
renderGroupJoin :: GUIState -> IO [UICmd]
renderGroupJoin gs = do
  now <- getMonotonicTime
  mAsk <- readIORef (gsGroupJoinAsk gs)
  let yes = fromIntegral W.groupJoinYes
  counts <- guiPayDrawn gs now [yes] [ (yes, joinWhat ask fee) | Just ask <- [mAsk], JoinFor fee <- [groupJoinChoice now ask] ]
  case mAsk of
    Nothing -> return []
    Just ask -> do
      let cancel lbl = Button (fromIntegral W.groupJoinCancel) (lbl <> "##gjoin")
          -- Cancel and Try again stay on the first line, Join under the question: the fee arrives while the window
          -- is open, and Join must not land under a click on its way to either of them.
          body = case groupJoinChoice now ask of
            JoinWaiting  -> [ cancel "Cancel", Separator, ColorText "Asking the group for its joining fee..." 0.6 0.6 0.6 ]
            JoinNoAnswer -> [ cancel "Cancel", SameLine, Button (fromIntegral W.groupJoinRetry) "Try again##gjoin", Separator
                            , UIText "Couldn't get this group's joining fee. Nothing was charged." ]
            JoinClosed   -> [ cancel "Close", Separator, UIText "This group is closed: you need an invitation to join." ]
            JoinFor fee
              | fee > 0   -> [ cancel "Cancel", Separator
                             , UIText ("Join " <> gjaName ask <> " for L$" <> T.pack (show fee) <> "?")
                             , costButton counts yes ("Join for L$" <> T.pack (show fee) <> "##gjoin") ]
              | otherwise -> [ cancel "Cancel", Separator
                             , UIText ("Join " <> gjaName ask <> "? It is free.")
                             , costButton counts yes "Join##gjoin" ]
      return $ [ SetWindowPos 400 220
               , SetWindowSize 360 0
               , PanelSpec.panelWindowCommand "GroupJoin"
               , ColorText (gjaName ask) 0.5 0.9 1.0
               , Separator ]
            ++ body ++ [ EndWindow ]

-- | The Group Info window ('GroupInfoView').
renderGroupProfile :: GUIState -> IO [UICmd]
renderGroupProfile gs = do
  view <- readIORef (gsGroupInfo gs)
  maybeGP <- readIORef (gsGroupProfile gs)
  case view of
    GroupInfoClosed -> return []
    GroupInfoRaise gid -> [] <$ writeIORef (gsGroupInfo gs) (GroupInfoOpen gid)
    GroupInfoOpen gid | Just gpd <- maybeGP, gpdGroupId gpd == gid -> renderGroupInfo gs gpd
    GroupInfoOpen _ -> return
      [ SetWindowPos 380 180, SetWindowSize 360 380, PanelSpec.panelWindowCommand "GroupInfo"
      , ColorText "Loading group info..." 0.5 0.5 0.5
      , Button 20400 "Close##gprofile"
      , EndWindow ]

renderGroupInfo :: GUIState -> GroupProfileData -> IO [UICmd]
renderGroupInfo gs gpd = do
      nameCache <- readIORef (gsNameCache gs)
      roles <- readIORef (gsGroupRoles gs)
      titles <- readIORef (gsGroupTitles gs)
      let closeBtnId = 20400 :: Word32
          founderName = case Map.lookup (gpdFounderId gpd) nameCache of
            Just n  -> n
            Nothing -> take 8 (gpdFounderId gpd) ++ "..."
          enrollStr = if gpdOpenEnroll gpd then "Yes" else "No"
          listedStr = if gpdShowInList gpd then "Yes" else "No"
          groupRoles = case Map.lookup (gpdGroupId gpd) roles of
            Just rs -> rs
            Nothing -> []
          groupTitles = case Map.lookup (gpdGroupId gpd) titles of
            Just ts -> ts
            Nothing -> []
          roleCmds
            | null groupRoles = []
            | otherwise =
                [ Separator
                , ColorText "Roles:" 0.6 0.6 0.6
                , TableBegin 0 "##groles" 3
                ] ++ concatMap renderRoleRow groupRoles ++
                [ TableEnd ]
          renderRoleRow ri =
            [ TableNextCol, UIText (griName ri)
            , TableNextCol, ColorText (griTitle ri) 0.6 0.6 0.6
            , TableNextCol, UIText (T.pack (show (griMemberCount ri)))
            ]
          titleCmds
            | null groupTitles = []
            | otherwise =
                [ Separator
                , ColorText "Titles:" 0.6 0.6 0.6
                ] ++ concatMap (renderTitleRow) (zip [0..] groupTitles)
          renderTitleRow (idx, ti) =
            let btnId = 20500 + idx :: Word32
                label = if gtiSelected ti
                        then "* " <> gtiTitle ti <> "##gt" <> T.pack (show idx)
                        else "  " <> gtiTitle ti <> "##gt" <> T.pack (show idx)
                color = if gtiSelected ti then (0.4, 1.0, 0.4) else (0.7, 0.7, 0.7)
                (r, g, b) = color
            in [ColorButton btnId label r g b]
      return $ [ SetWindowPos 380 180
               , SetWindowSize 360 380
               , PanelSpec.panelWindowCommand "GroupInfo"
               , ColorText (gpdName gpd) 0.5 0.9 1.0
               , Separator
               , TableBegin 0 "##gprofile_info" 2
               , TableNextCol, ColorText "Members" 0.6 0.6 0.6
               , TableNextCol, UIText (T.pack (show (gpdMemberCount gpd)))
               , TableNextCol, ColorText "Roles" 0.6 0.6 0.6
               , TableNextCol, UIText (T.pack (show (gpdRoleCount gpd)))
               , TableNextCol, ColorText "Founder" 0.6 0.6 0.6
               , TableNextCol, UIText (T.pack founderName)
               , TableNextCol, ColorText "Enrollment" 0.6 0.6 0.6
               , TableNextCol, UIText (T.pack enrollStr)
               , TableNextCol, ColorText "Join Fee" 0.6 0.6 0.6
               , TableNextCol, UIText ("L$" <> T.pack (show (gpdMemberFee gpd)))
               , TableNextCol, ColorText "Listed" 0.6 0.6 0.6
               , TableNextCol, UIText (T.pack listedStr)
               , TableNextCol, ColorText "Balance" 0.6 0.6 0.6
               , TableNextCol, UIText ("L$" <> T.pack (show (gpdMoney gpd)))
               , TableEnd
               , Separator
               , ColorText "Charter:" 0.6 0.6 0.6
               , BeginChild "##charter" 0 80 True
               ] ++ uiTextFull (gpdCharter gpd)  -- a charter can be long; one UIText keeps 127 bytes
               ++ [ EndChild
               ] ++ roleCmds ++ titleCmds ++
               [ Button closeBtnId "Close##gprofile"
               , EndWindow
               ]

-- | Performance dashboard: frame timing, scene stats, cache stats, draw distance.
renderPerfPanel :: GUIState -> PanelContext -> IO [UICmd]
renderPerfPanel gs ctx = do
  drawDist <- readIORef (gsDrawDistance gs)
  simF <- readIORef (gsSimFPS gs)
  physF <- readIORef (gsPhysFPS gs)
  tdil <- readIORef (gsTimeDilation gs)
  actScr <- readIORef (gsActiveScripts gs)
  actObj <- readIORef (gsActiveObjects gs)
  -- MISC-1: emit ONLY the active tab's body (the live renderer stacked all three).
  -- TabItem selected flags stay False so ImGui owns click selection; TabChanged
  -- 13001/13002/13003 handlers in EventHandlers.hs drive this index.
  activeTab <- readIORef (gsPerfActiveTab gs)
  -- Live VRAM snapshot (queried from Vulkan via VK_EXT_memory_budget). Cheap
  -- once-per-frame query; only runs while the Perf panel is open.
  fstats <- rendererGetFrameStats
  -- [BMAP] last-window core utilisation (pure IORef read; the sampling already
  -- happened on the ledger's window boundary). All zeros until the first window.
  (cuLogPct, cuPhyPct, cuBusy, cuLog, cuPhy) <- BMAP.bmapCoreUtil
  let fps = pcFps ctx
      fpsColor
        | fps >= 30 = (0.2, 1.0, 0.2)   -- green
        | fps >= 15 = (1.0, 0.8, 0.2)   -- yellow
        | otherwise = (1.0, 0.3, 0.3)   -- red
      (fR, fG, fB) = fpsColor
      showMs v = T.pack $ showFFloat (Just 1) v "ms"
      (texOk, texFail, texDl)   = pcTexStats ctx
      (meshOk, meshFail, meshDl) = pcMeshStats ctx
      (animOk, animFail, animDl) = pcAnimStats ctx
      frameBudget = 16.67 :: Float  -- 60 FPS target
      framePct = min 1.0 (pcFrameMs ctx / frameBudget)
      -- VRAM (device-local heaps) from the live Vulkan budget query.
      vramUsedMB   = fromIntegral (fsVramUsageDeviceMB fstats)  :: Int
      vramBudgetMB = fromIntegral (fsVramBudgetDeviceMB fstats) :: Int
      vramHostMB   = fromIntegral (fsVramUsageHostMB fstats)    :: Int
      vramPct = if vramBudgetMB > 0
                  then min 1.0 (fromIntegral vramUsedMB / fromIntegral vramBudgetMB)
                  else 0 :: Float
      vramColor
        | vramPct >= 0.90 = (1.0, 0.3, 0.3)   -- red: at/over the limit
        | vramPct >= 0.75 = (1.0, 0.8, 0.2)   -- yellow: tight
        | otherwise       = (0.2, 1.0, 0.2)   -- green
      (vR, vG, vB) = vramColor
      vramText = T.pack $ if vramBudgetMB > 0
        then show vramUsedMB ++ " / " ++ show vramBudgetMB ++ " MB ("
             ++ show (round (vramPct * 100) :: Int) ++ "%)"
        else show vramUsedMB ++ " MB"
      -- Sim stats colors
      simFpsColor
        | simF >= 40 = (0.2, 1.0, 0.2)
        | simF >= 20 = (1.0, 0.8, 0.2)
        | otherwise  = (1.0, 0.3, 0.3)
      (sR, sG, sB) = simFpsColor
      tdilColor
        | tdil >= 0.95 = (0.2, 1.0, 0.2)
        | tdil >= 0.7  = (1.0, 0.8, 0.2)
        | otherwise    = (1.0, 0.3, 0.3)
      (tR, tG, tB) = tdilColor
      -- [BMAP] core utilisation cell. Colour tracks how much of the box is actually
      -- working: red below a third, green past 60% -- the bar the job-system arc is
      -- aiming at. "..." until the first ledger window closes; never a fake 0%.
      coreText
        | cuLog <= 0 = "measuring..."
        | otherwise  = T.pack $ showFFloat (Just 0) cuLogPct "% of " ++ show cuLog
                       ++ "L / " ++ showFFloat (Just 0) cuPhyPct "% of "
                       ++ (if cuPhy > 0 then show cuPhy ++ "P" else "?P")
                       ++ "  (" ++ showFFloat (Just 1) cuBusy "" ++ " busy, "
                       ++ showFFloat (Just 1) (fromIntegral cuLog - cuBusy) "" ++ " idle)"
      coreColor
        | cuLog <= 0     = (0.6, 0.6, 0.6)   -- no window yet
        | cuLogPct >= 60 = (0.2, 1.0, 0.2)
        | cuLogPct >= 35 = (1.0, 0.8, 0.2)
        | otherwise      = (1.0, 0.3, 0.3)
      (cuR, cuG, cuB) = coreColor
      -- Tab: Timing
      timingTab =
        [ TabItem 13001 "Timing" False
        ] ++ (if activeTab == 0 then
        [ ColorText (T.pack $ show (round fps :: Int) ++ " FPS") fR fG fB
        , SameLine
        , UIText (T.pack $ "  (" ++ showFFloat (Just 1) (pcFrameMs ctx) "ms)")
        , ProgressBar framePct "frame budget"
        , Separator
        , TableBegin 0 "##timing_tbl" 2
        , TableNextCol, ColorText "CPU" 0.6 0.6 0.6
        , TableNextCol, UIText (showMs (pcCpuMs ctx))
        , TableNextCol, ColorText "GPU" 0.6 0.6 0.6
        , TableNextCol, UIText (showMs (pcGpuMs ctx))
        , TableNextCol, ColorText "Total" 0.6 0.6 0.6
        , TableNextCol, UIText (showMs (pcFrameMs ctx))
        , TableNextCol, ColorText "VRAM" 0.6 0.6 0.6
        , TableNextCol, ColorText vramText vR vG vB
        , TableNextCol, ColorText "Host" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show vramHostMB <> " MB"))
        -- [BMAP] core utilisation: the one number the job-system work is trying to
        -- drive up. Read from the last closed [THREAD-LEDGER] window (no query here).
        , TableNextCol, ColorText "Cores" 0.6 0.6 0.6
        , TableNextCol, ColorText coreText cuR cuG cuB
        , TableEnd
        , ProgressBar vramPct ("VRAM " <> vramText)
        , Separator
        , SliderFloat 6001 "Draw Dist" drawDist 32 512
        ] else []) ++
        [ TabItemEnd
        ]
      -- Tab: Scene
      sceneTab =
        [ TabItem 13002 "Scene" False
        ] ++ (if activeTab == 1 then
        [ TableBegin 0 "##scene_tbl" 2
        , TableNextCol, ColorText "Objects" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcObjectCount ctx)) <> "/" <> T.pack (show (pcTotalObjects ctx)))
        , TableNextCol, ColorText "Draws" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcDrawCalls ctx)))
        , TableNextCol, ColorText "Culled" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcCulledCount ctx)))
        , TableNextCol, ColorText "Mesh" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcMeshCount ctx)))
        , TableNextCol, ColorText "Sculpt" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcSculptCount ctx)))
        , TableNextCol, ColorText "Avatars" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (pcAvatarCount ctx)))
        , TableEnd
        , Separator
        , ColorText "Caches" 0.7 0.7 0.7
        , TableBegin 0 "##cache_tbl" 4
        , TableNextCol, ColorText "" 0.6 0.6 0.6
        , TableNextCol, ColorText "OK" 0.6 0.6 0.6
        , TableNextCol, ColorText "Fail" 0.6 0.6 0.6
        , TableNextCol, ColorText "DL" 0.6 0.6 0.6
        , TableNextCol, ColorText "Tex" 0.7 0.7 0.7
        , TableNextCol, UIText (T.pack (show texOk))
        , TableNextCol, UIText (T.pack (show texFail))
        , TableNextCol, UIText (T.pack (show texDl))
        , TableNextCol, ColorText "Mesh" 0.7 0.7 0.7
        , TableNextCol, UIText (T.pack (show meshOk))
        , TableNextCol, UIText (T.pack (show meshFail))
        , TableNextCol, UIText (T.pack (show meshDl))
        , TableEnd
        ] else []) ++
        [ TabItemEnd
        ]
      -- Tab: Sim
      simTab =
        [ TabItem 13003 "Sim" False
        ] ++ (if activeTab == 2 then
        [ TableBegin 0 "##sim_tbl" 2
        , TableNextCol, ColorText "Sim FPS" 0.6 0.6 0.6
        , TableNextCol, ColorText (T.pack (show (round simF :: Int))) sR sG sB
        , TableNextCol, ColorText "Phys FPS" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show (round physF :: Int)))
        , TableNextCol, ColorText "Dilation" 0.6 0.6 0.6
        , TableNextCol, ColorText (T.pack (showFFloat (Just 3) tdil "")) tR tG tB
        , TableNextCol, ColorText "Scripts" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show actScr))
        , TableNextCol, ColorText "Active Obj" 0.6 0.6 0.6
        , TableNextCol, UIText (T.pack (show actObj))
        , TableEnd
        ] else []) ++
        [ TabItemEnd
        ]
  let (px, py) = panelCascadePos 2006
  -- S3 (2026-11-04): declared size + a 0.75x minimum (see renderFriends).
  return $ [ SetWindowPos px py, SetWindowSize 420 380, SetWindowMinSize 315 285
     , PanelSpec.panelWindowCommand "Perf"
     , TabBarBegin 13000 "##perf_tabs"
     ] ++ timingTab ++ sceneTab ++ simTab ++
     [ TabBarEnd
     , EndWindow
     ]

-- | Network monitor: packet/byte counters, bandwidth.  The 'Maybe DockSlot' is the panel's quarter-dock slot, if any.
renderNetwork :: Maybe DockSlot -> PanelContext -> [UICmd]
renderNetwork slot ctx =
  let (pktsRecv, pktsSent, bytesRecv, bytesSent) = pcNetStats ctx
      (rPktR, rPktS, rBytR, rBytS) = pcNetRates ctx
      fmtBytes n
        | n >= 1048576 = showFFloat (Just 1) (fromIntegral n / 1048576.0 :: Float) " MB"
        | n >= 1024    = showFFloat (Just 1) (fromIntegral n / 1024.0 :: Float) " KB"
        | otherwise    = show n ++ " B"
      fmtRate n
        | n >= 1048576 = showFFloat (Just 1) (fromIntegral n / 1048576.0 :: Float) " MB/s"
        | n >= 1024    = showFFloat (Just 1) (fromIntegral n / 1024.0 :: Float) " KB/s"
        | otherwise    = show n ++ " B/s"
      region = pcRegionName ctx
      (nx, ny) = panelCascadePos 2008
      -- A readable size on EVERY open (BH2-F3): with none, ImGui fitted the window to its wrapped text, ~125 px
      -- wide, one letter per line, running down over the bottom bar. The same rule as the Notifications history
      -- (Envy 11-03): SetWindowSize alone is FirstUseEver, which a narrow size saved in the layout file beats, so
      -- an undocked open also gets the size on appearance; a quarter-dock slot owns the size there ('applyDock').
      openSize = case slot of
        Just _  -> []
        Nothing -> [ SetWindowSizeOnAppearance 480 300 ]
  in [ SetWindowPos nx ny, SetWindowSize 480 300 ] ++ openSize ++
     [ PanelSpec.panelWindowCommand "Network"
     , ColorText ("Region: " <> if T.null region then "(unknown)" else region) 0.5 0.8 1.0
     , Separator
     , TableBegin 0 "##net_tbl" 3
     , TableNextCol, ColorText "" 0.6 0.6 0.6
     , TableNextCol, ColorText "Received" 0.6 0.6 0.6
     , TableNextCol, ColorText "Sent" 0.6 0.6 0.6
     , TableNextCol, ColorText "Packets" 0.7 0.7 0.7
     , TableNextCol, UIText (T.pack $ show pktsRecv ++ " (" ++ show rPktR ++ "/s)")
     , TableNextCol, UIText (T.pack $ show pktsSent ++ " (" ++ show rPktS ++ "/s)")
     , TableNextCol, ColorText "Bytes" 0.7 0.7 0.7
     , TableNextCol, UIText (T.pack $ fmtBytes bytesRecv ++ " (" ++ fmtRate rBytR ++ ")")
     , TableNextCol, UIText (T.pack $ fmtBytes bytesSent ++ " (" ++ fmtRate rBytS ++ ")")
     , TableEnd
     , Separator
     , ColorText "Bandwidth" 0.7 0.7 0.7
     , UIText ("  Recv: " <> T.pack (fmtBytes bytesRecv)
               <> "  (" <> T.pack (fmtRate rBytR) <> ")")
     , UIText ("  Sent: " <> T.pack (fmtBytes bytesSent)
               <> "  (" <> T.pack (fmtRate rBytS) <> ")")
     , UIText ("  Total: " <> T.pack (fmtBytes (bytesRecv + bytesSent)))
     , EndWindow
     ]

-- | Derender list: shows hidden objects with "Show" buttons, search filter, table layout.
renderDerender :: GUIState -> IO [UICmd]
renderDerender gs = do
  derendered <- readIORef (gsDerendered gs)
  names <- readIORef (gsDerenderedNames gs)
  let items = Set.toList derendered
      count = length items
      clearBtnId = 4001 :: Word32
      -- B1 §10.1: cap to 100 so Show-button IDs stay in the 4100-4199 dispatch
      -- band (idx >= 100 would emit 4200+ and collide with inspector/context).
      itemCmds = concatMap (renderDerenderItem names) (zip [0..] (take 100 items))
  let (dx, dy) = panelCascadePos 2007
  -- S3 (2026-11-04): declared size + a 0.75x minimum (see renderFriends).
  return $ [ SetWindowPos dx dy, SetWindowSize 380 300, SetWindowMinSize 285 225
           , PanelSpec.panelWindowCommand "Derender"
           , UIText (T.pack $ show count ++ " objects hidden")
           , SameLine
           , Button clearBtnId "Clear All"
           , Separator
           , BeginChild "##derender_scroll" 0 0 False
           , TableBegin 0 "##derender_tbl" 3
           , TableNextCol, ColorText "Name" 0.6 0.6 0.6
           , TableNextCol, ColorText "ID" 0.6 0.6 0.6
           , TableNextCol, ColorText "" 0.6 0.6 0.6
           ]
        ++ itemCmds
        ++ [ TableEnd, EndChild, EndWindow ]

renderDerenderItem :: Map.Map Word32 Text -> (Int, Word32) -> [UICmd]
renderDerenderItem names (idx, localId) =
  let btnId = 4100 + fromIntegral idx :: Word32
      name = case Map.lookup localId names of
               Just n  -> T.take 25 n
               Nothing -> "(unknown)"
      idStr = T.pack $ "#" ++ show localId
  in [ TableNextCol, UIText name
     , TableNextCol, ColorText idStr 0.5 0.5 0.5
     , TableNextCol, Button btnId ("Show##" <> T.pack (show idx))   -- [TWIN-NAMES] one name for each row
     ]

-- | Object inspector: shows picked object info with derender button.
renderInspector :: GUIState -> PanelContext -> IO [UICmd]
renderInspector gs ctx = do
  maybePick <- readIORef (gsPickedObject gs)
  case maybePick of
    Nothing -> return []
    Just po -> do
      let derBtnId = 4200 :: Word32
          closeBtnId = 4201 :: Word32
          touchBtnId = 4202 :: Word32
          sitBtnId = 4203 :: Word32
          payBtnId = 4204 :: Word32
          profileBtnId = 4205 :: Word32
          copyUuidBtnId = 4206 :: Word32
          isAvatar = poType po == "Avatar"
          posStr = T.pack $ "(" ++ show (round (poPosX po) :: Int) ++ ", "
                         ++ show (round (poPosY po) :: Int) ++ ", "
                         ++ show (round (poPosZ po) :: Int) ++ ")"
          (cx, cy, cz) = pcCamPos ctx
          dx = poPosX po - cx; dy = poPosY po - cy; dz = poPosZ po - cz
          distFromCam = sqrt (dx*dx + dy*dy + dz*dz)
          hasPos = poPosX po /= 0 || poPosY po /= 0 || poPosZ po /= 0
      nameCache <- readIORef (gsNameCache gs)
      groups <- readIORef (gsGroups gs)
      let ownerStr = poOwnerUUID po
          ownerName = if T.null ownerStr then ""
                      else case Map.lookup (T.unpack ownerStr) nameCache of
                        Just n  -> T.pack n
                        Nothing -> ownerStr
          desc = poDescription po
          ownerLine = if T.null ownerStr then []
                      else [ColorText "Owner:" 0.6 0.6 0.6, SameLine, UIText (" " <> ownerName)]
          descLine = if T.null desc then []
                     else uiTextFull ("Desc: " <> desc)  -- up to 255 bytes; one UIText keeps 127
          -- Group line
          groupStr = poGroupUUID po
          isNullGroup = T.null groupStr || groupStr == "00000000-0000-0000-0000-000000000000"
          groupName = if isNullGroup then ""
                      else case [giName gi | gi <- groups, giGroupId gi == T.unpack groupStr] of
                        (n:_) -> T.pack n
                        []    -> T.take 8 groupStr <> "..."
          groupLine = if isNullGroup then []
                      else [ColorText "Group:" 0.6 0.6 0.6, SameLine, UIText (" " <> groupName)]
          -- Permissions (from nextOwnerMask: what next owner gets)
          permCopy     = poNextOwnerMask po .&. 0x00008000 /= 0
          permModify   = poNextOwnerMask po .&. 0x00004000 /= 0
          permTransfer = poNextOwnerMask po .&. 0x00002000 /= 0
          hasPerms = poNextOwnerMask po /= 0
          permBadge c True  = ColorText c 0.3 1.0 0.3
          permBadge c False = ColorText c 0.5 0.3 0.3
          permsLine = if not hasPerms || isAvatar then []
                      else [ ColorText "Perms:" 0.6 0.6 0.6
                           , SameLine, permBadge " C" permCopy
                           , SameLine, permBadge " M" permModify
                           , SameLine, permBadge " T" permTransfer
                           ]
          -- Sale info
          saleTypeStr = case poSaleType po of
            1 -> "Original"; 2 -> "Copy"; 3 -> "Contents"; _ -> ""
          saleLine = if poSaleType po == 0 || isAvatar then []
                     else [ ColorText ("For Sale: L$" <> T.pack (show (poSalePrice po))
                                       <> " (" <> saleTypeStr <> ")") 0.2 0.9 0.2 ]
      return $ [ SetWindowPos 400 300
             , SetWindowSize 280 0  -- auto-height
             , PanelSpec.panelWindowCommand "Inspector"
             , ColorText (poType po) 0.4 0.8 1.0
             , SameLine
             , UIText (T.pack $ " #" ++ show (poLocalID po))
             , UIText ("Name: " <> poName po)
             ] ++ ownerLine ++ groupLine ++ descLine ++ permsLine ++ saleLine ++
             (if hasPos then
               [ UIText ("Pos:  " <> posStr)
               , SameLine
               , ColorText (" " <> T.pack (show (round distFromCam :: Int)) <> "m") 0.5 0.5 0.5]
              else [UIText ("Pos:  " <> posStr)]) ++
             [ Separator
             , Button touchBtnId "Touch"
             , SameLine
             , Button sitBtnId "Sit"
             , SameLine
             , Button payBtnId "Pay"
             ] ++ (if isAvatar then [SameLine, Button profileBtnId "Profile"] else [])
             ++ [ Button derBtnId "Derender"
             , SameLine
             , Button closeBtnId "Close"
             , EndWindow
             ]

-- | Right-click context menu: compact popup at mouse position.
renderContextMenu :: GUIState -> IO [UICmd]
renderContextMenu gs = do
  maybeCm <- readIORef (gsContextMenu gs)
  (winW, winH) <- readIORef (gsWindowSize gs)
  let fit cm = FitWindowToContentAt (cmMouseX cm) (cmMouseY cm) winW winH
  case maybeCm of
    Nothing -> return []
    -- HUD attachment (right-click over a screen-space HUD): reduced menu —
    -- Touch/Sit/Pay/Derender are world-object actions that make no sense (or
    -- are half-wired) for a worn HUD. Detach (4320) is the headline action
    -- (yeuph 2026-07-11: "right-clicking a HUD needs a menu that says Detach").
    Just cm | cmObjType cm == "HUD" -> do
      let name = if T.null (cmName cm) then "(unknown)" else cmName cm
      -- Position lock (yeuph 2026-07-11): a locked HUD can't be dragged and its
      -- offset is frozen across saves. The button toggles and reflects state.
      locked <- hudIsLocked (cmHudState cm)
      let lockLabel = if locked then "Unlock Position" else "Lock Position"
      -- ImGui measures the complete rows and clamps the result to the viewport.
      return [ fit cm
             , PanelSpec.panelWindowCommand "ContextMenu"
             , ColorText name 0.9 0.9 0.4
             , SameLine, ColorText " HUD" 1.0 0.6 0.8
             , Separator
             , Button 4307 "Inspect"
             , SameLine, Button 4317 "Copy Key"
             , Tooltip "Copy UUID to clipboard"
             , Button 4321 lockLabel
             , Tooltip "Freeze this HUD's position (no dragging); persists across sessions"
             , Button 4320 "Detach HUD"
             , SameLine, Button 4306 "Close"
             , EndWindow
             ]
    Just cm -> do
      let isAvatar = cmObjType cm == "Avatar"
          name = if T.null (cmName cm) then "(unknown)" else cmName cm
          uuidStr = uuidToString (cmFullID cm)
      isMuted <- if isAvatar
                 then guiIsMuted gs uuidStr
                 else return False
      isWatched <- if isAvatar
                   then guiIsWatched gs uuidStr
                   else return False
      let muteLabel = if isMuted then "Unmute" else "Mute"
          watchLabel = if isWatched then "Unwatch" else "Watch"
      let typeColor = case cmObjType cm of
            "Avatar" -> (0.4, 0.9, 0.5)
            "Mesh"   -> (0.5, 0.7, 1.0)
            "Sculpt" -> (0.8, 0.6, 1.0)
            _        -> (0.9, 0.8, 0.4)
          (tR, tG, tB) = typeColor
      return $ [ fit cm
               , PanelSpec.panelWindowCommand "ContextMenu"
               , ColorText name 0.9 0.9 0.4
               , SameLine, ColorText (" " <> cmObjType cm) tR tG tB
               , Separator
               -- Actions
               , Button 4307 "Inspect"
               , SameLine, Button 4311 "Zoom"
               , Button 4300 "Touch"
               , SameLine, Button 4301 "Sit"
               -- 2026-06-10 yeuph: Stand Up always available (a one-shot
               -- AGENT_CONTROL_STAND_UP is harmless when not seated)
               , Button 4319 "Stand Up"
               , Button 4302 "Pay"
               , SameLine, Button 4317 "Copy Key"
               , Tooltip "Copy UUID to clipboard"
               ] ++ (if isAvatar
                     then [ Separator
                          , Button 4303 "Profile"
                          , SameLine, Button 4304 "IM"
                          , Button 4308 "TP Offer"
                          , SameLine, Button 4309 "Add Friend"
                          , Button 4310 muteLabel
                          , SameLine, Button 4318 watchLabel ]
                          -- [STEP-A] The click hit one of OUR worn attachments: take it off.
                          ++ (case cmSelfAttach cm of
                                Just _ -> [ Separator
                                          , Button 4327 "Detach"
                                          , Tooltip "Take off the worn item you clicked (back to your inventory)"
                                          , SameLine, Button 4328 "Drop"
                                          , Tooltip "Take off the worn item you clicked and leave it on the ground here" ]
                                Nothing -> [])
                          ++ [ Separator
                          , ColorText "Admin" 0.6 0.4 0.4
                          , ColorButton 4312 "Eject" 0.7 0.3 0.2
                          , SameLine, ColorButton 4313 "Ban" 0.8 0.2 0.2
                          , ColorButton 4314 "Freeze" 0.7 0.5 0.2
                          , SameLine, ColorButton 4315 "Unfreeze" 0.5 0.5 0.2
                          ]
                     else [ Separator
                          , Button 4316 "Return" ]
                          -- Our own object, standing in the world: wear it. The owner arrives
                          -- with the properties reply, so this appears a moment after opening;
                          -- on Return's row, so the rows below never move under the cursor.
                          ++ (if cmInWorld cm && cmOwnedBySelf cm
                                then [ SameLine
                                     , Button 4322 "Attach to Skull"
                                     , Tooltip "Wear it on your head (Skull point); keeps what you already wear there" ]
                                else [])
                          -- [STEP-A] Our own in-world object: Take / Take Copy / Delete / Attach...
                          ++ (if cmInWorld cm && cmOwnedBySelf cm
                                then [ Button 4323 "Take"
                                     , Tooltip "Pick it up into your Objects folder"
                                     , SameLine, Button 4325 "Delete"
                                     , Tooltip "Move it to your Trash (the Trash is not emptied)" ]
                                     ++ (if cmCanCopy cm
                                           then [ SameLine, Button 4324 "Take Copy"
                                                , Tooltip "Put a copy in your Objects folder; it stays here" ]
                                           else [])
                                     ++ [ Button 4326 (if cmAttachList cm then "Attach... (hide)" else "Attach...")
                                        , Tooltip "Wear it at a body point; keeps what you already wear there" ]
                                     ++ (if cmAttachList cm
                                           then [ BeginChild "##stepAattachPts" 220 180 True ]
                                                ++ [ Button (fromIntegral i) (T.pack n)
                                                   | (i, _, n) <- BP.attachMenuPoints attachmentPointNames ]
                                                ++ [ EndChild ]
                                           else [])
                                else []))
               ++ [ Button 4305 "Derender"
               , Separator
               , Button 4306 "Close"
               , EndWindow
               ]

-- | Hover-outline overlay (v2): when annotation-mode is active AND the
-- cursor is hovering a mesh, draw a blue rectangular outline around the
-- screen-space bbox. Provides visual confidence that the right mesh will
-- be captured on left-click (replaces the bind-pose-sphere-raycast guess
-- with rendered-pixel-derived target). See Viewer.AnnotationTool.
renderAnnotationHoverOutline :: GUIState -> Float -> Float -> IO [UICmd]
renderAnnotationHoverOutline gs winW winH = do
  let as = gsAnnotation gs
  modeOn <- Annot.isAnnotationModeActive as
  if not modeOn then return []
  else do
    mHov <- Annot.getAnnotationHover as
    case mHov of
      Nothing -> return []
      Just h -> do
        let x0 = Annot.ahScreenMinX h
            y0 = Annot.ahScreenMinY h
            x1 = Annot.ahScreenMaxX h
            y1 = Annot.ahScreenMaxY h
            w  = max 1 (x1 - x0)
            ht = max 1 (y1 - y0)
            cx = (x0 + x1) * 0.5
            cy = (y0 + y1) * 0.5
            -- Circle radius: use the smaller half-extent so the circle
            -- inscribes the bbox cleanly. Adds explicit visual locus to
            -- complement the bbox; per yeuph "scaled by world-radius/cam-depth"
            -- already encoded in the bbox half-extents from OpenGirl.hs.
            radius = min w ht * 0.5
            thick = 3.0 :: Float
            -- Blue: bright cyan-ish; visually distinct from typical UI
            r = 0.2; g = 0.6; b = 1.0
            -- 36-segment circle approximation via DrawLine (since
            -- DrawCircleFilled is opaque and would obscure mesh; outline
            -- via line-segments gives a ring-shape over the mesh).
            nSegs = 36 :: Int
            segs =
              [ DrawLine (cx + radius * cos a0) (cy + radius * sin a0)
                         (cx + radius * cos a1) (cy + radius * sin a1)
                         r g b
              | i <- [0 .. nSegs - 1]
              , let a0 = (fromIntegral i / fromIntegral nSegs) * 2 * pi
                    a1 = (fromIntegral (i+1) / fromIntegral nSegs) * 2 * pi
              ]
        -- "####" prefix → engine applies NoBackground + NoInputs + NoNav +
        -- NoBringToFrontOnFocus flags so the overlay window is invisible
        -- and click-through (does not capture mouse from viewport).
        -- Window covers full viewport so DrawRectFilled coords aren't clipped.
        return $
          [ SetWindowPosAlways 0 0
          , SetWindowSizeAlways winW winH
          , PanelSpec.panelWindowCommand "AnnotationHoverOverlay"
          -- Bounding box (existing)
          , DrawRectFilled x0       y0       w     thick r g b   -- top
          , DrawRectFilled x0       (y1-thick) w   thick r g b   -- bottom
          , DrawRectFilled x0       y0       thick ht    r g b   -- left
          , DrawRectFilled (x1-thick) y0     thick ht    r g b   -- right
          -- Circle approximation (Option B addition; per yeuph dispatch)
          -- — drawn AFTER bbox so it sits on top.
          ] ++ segs ++
          [ EndWindow
          ]

-- | Annotation panel: when annotation-mode is active AND a mesh has been
-- picked, draw a small floating panel that lets the user classify the
-- visual bug + save it to JSON Lines. See Viewer.AnnotationTool.
renderAnnotationPanel :: GUIState -> IO [UICmd]
renderAnnotationPanel gs = do
  let as = gsAnnotation gs
  modeOn <- Annot.isAnnotationModeActive as
  mDraft <- Annot.getAnnotationDraft as
  saved <- Annot.getSavedCount as
  case (modeOn, mDraft) of
    (False, _) -> return []
    (True, Nothing) -> return
      [ SetWindowPos 12 60
      , SetWindowSize 360 0
      , PanelSpec.panelWindowCommand "AnnotationHint"
      , ColorText "Annotation mode: ON" 0.95 0.85 0.4
      , UIText "Left-click a mesh in the viewport to capture."
      , UIText (T.pack ("Saved this session: " ++ show saved))
      , Separator
      , UIText "Ctrl+Shift+A to exit annotation mode."
      , EndWindow
      ]
    (True, Just d) -> do
      classIdx <- Annot.getWrongClassIdx as
      severity <- Annot.getSeverity as
      let meshShort  = take 8 (Annot.adMeshUUID d)
          parentShort = case Annot.adAvatarUUID d of
            Just p  -> take 8 p
            Nothing -> "(none)"
          (cx, cy, cz) = Annot.adCamPos d
          (ox, oy, oz) = Annot.adObjectPos d
          fmtF x = showFFloat (Just 1) x ""
          comboLabel = case Annot.wrongClassLabels of
            xs | classIdx >= 0 && classIdx < length xs -> xs !! classIdx
            _ -> "Other"
          comboItems = zipWith
            (\i lbl -> ComboItem 4405 lbl i (i == classIdx))
            [0 ..] Annot.wrongClassLabels
      return $
        [ SetWindowPos 12 60
        , SetWindowSize 380 0
        , PanelSpec.panelWindowCommand "Annotation"
        , ColorText (T.pack ("Mesh: " ++ meshShort ++ "   Parent: " ++ parentShort))
            0.85 0.95 0.85
        , UIText (T.pack ("Type: " ++ Annot.adObjType d
                           ++ "   LocalID: " ++ show (Annot.adObjectLocalID d)))
        , UIText (T.pack ("Frame: " ++ show (Annot.adFrame d)
                           ++ "   Region: " ++ T.unpack (Annot.adRegionName d)))
        , UIText (T.pack ("Cam: (" ++ fmtF cx ++ ", " ++ fmtF cy ++ ", " ++ fmtF cz ++ ")"))
        , UIText (T.pack ("Obj: (" ++ fmtF ox ++ ", " ++ fmtF oy ++ ", " ++ fmtF oz ++ ")"))
        , Separator
        , UIText "Wrong class:"
        , ComboBegin 4405 comboLabel classIdx
        ] ++ comboItems ++
        [ ComboEnd
        , SliderFloat 4403 "Severity" (fromIntegral severity) 1 5
        , UIText "Description (optional):"
        , InputTextPersist 4404 "##annot_desc" 360
        , Separator
        , Button 4400 "Save annotation"
        , SameLine
        , Button 4401 "Cancel"
        , Separator
        , ColorText (T.pack ("Saved this session: " ++ show saved)) 0.7 0.85 0.7
        , EndWindow
        ]

-- | Profile panel: shows avatar profile info.
renderProfile :: GUIState -> IO [UICmd]
renderProfile gs = do
  maybeProfile <- readIORef (gsProfile gs)
  case maybeProfile of
    Nothing -> return []
    Just prof -> do
      let closeBtnId = 4210 :: Word32
          imBtnId = 4211 :: Word32
          payBtnId = 4212 :: Word32
          muteBtnId = 4213 :: Word32
          tpOfferBtnId = 4214 :: Word32
          addFriendBtnId = 4215 :: Word32
          editBtnId = 4216 :: Word32
          saveBtnId = 4217 :: Word32
          cancelBtnId = 4218 :: Word32
          aboutInputId = 4219 :: Word32
          copyUuidBtnId = 4220 :: Word32
          partnerStr = if apPartnerId prof == "" || all (== '0') (filter (/= '-') (apPartnerId prof))
                       then "(none)"
                       else apPartnerId prof
      nameCache <- readIORef (gsNameCache gs)
      let partnerName = case Map.lookup (apPartnerId prof) nameCache of
            Just n  -> n
            Nothing -> partnerStr
      friends <- readIORef (gsFriends gs)
      isMuted <- guiIsMuted gs (apAvatarId prof)
      ourAgent <- readIORef (gsOurAgentId gs)
      editMode <- readIORef (gsProfileEditMode gs)
      aboutH <- readIORef (gsProfileAboutH gs)
      -- Owner 09-27: avatar picture in Profile. The fetch worker (OpenGirl.hs; no-op under replay)
      -- HTTP-fetches + J2K-decodes off-thread into PPDecoded; the GPU upload happens HERE, on the render
      -- thread (PanelSubmit runs there), once per image UUID. Drawn top-left; the content starts below.
      let imgUuid = apImageId prof
          hasImg  = any (\c -> c /= '0' && c /= '-') imgUuid
      pics <- readIORef (gsProfilePics gs)
      picState <- if not hasImg then pure Nothing else case Map.lookup imgUuid pics of
        Nothing -> do
          modifyIORef' (gsProfilePics gs) (Map.insert imgUuid PPFetching)
          fetchPic <- readIORef (gsProfilePicFetch gs)
          fetchPic imgUuid
          pure Nothing
        Just (PPDecoded w h fp) -> do
          imId <- withForeignPtr fp $ \px -> do
            texH <- rendererCreateTextureUI (fromIntegral w) (fromIntegral h) (castPtr px)
            rendererTextureToImGuiId texH
          modifyIORef' (gsProfilePics gs) (Map.insert imgUuid (PPReady imId w h))
          pure (Just (imId, w, h))
        Just (PPReady imId w h) -> pure (Just (imId, w, h))
        Just _ -> pure Nothing
      let picW = 192 :: Float
          picCmds = case picState of
            Just (imId, w, h) | w > 0 ->
              let ph = picW * fromIntegral h / fromIntegral w
              in [ SetCursorPos 10 44, DrawImage imId 10 44 picW ph, SetCursorPos 10 (44 + ph + 6) ]
            _ -> []
      let muteLabel = if isMuted then "Unmute" else "Mute"
          isOwnProfile = ourAgent == apAvatarId prof && not (null ourAgent)
          -- Show friend/online status
          friendStatus = case Map.lookup (apAvatarId prof) friends of
            Just fi -> if fiOnline fi
                       then [SameLine, ColorText " (Online)" 0.2 1.0 0.2]
                       else [SameLine, ColorText " (Offline)" 0.5 0.5 0.5]
            Nothing -> []
          -- About section: edit mode vs view mode
          aboutText = T.pack (apAboutText prof)
          -- Whole and small enough for the box (ProfileEdit); Edit (EventHandlers 4216) puts it in there.
          aboutFits = ProfileEdit.aboutEditable aboutText
          aboutSection = if editMode && isOwnProfile
            then if aboutFits
              then [ ColorText "About:" 0.6 0.6 0.6
                   , SameLine, ColorText " (editing; Ctrl+Enter = new line)" 0.8 0.8 0.3
                   , InputTextMulti aboutInputId T.empty 8
                   ]
              -- Too long for the box, or perhaps cut already: shown, not edited. Save would send
              -- the cut text over the server's copy.
              else [ ColorText "About:" 0.6 0.6 0.6
                   , BeginChild "##about" 0 aboutH True ]
                   ++ uiTextFull aboutText
                   ++ [ EndChild
                      , ColorText (ProfileEdit.aboutReadOnlyNote aboutText) 0.8 0.6 0.3
                      ]
            -- Owner 09-27: "About" much larger, in a pane whose height the user drags (HSplitter
            -- 16260 below it; default 260 px, was a fixed 100). The window's default size grew too.
            else [ ColorText "About:" 0.6 0.6 0.6
                 , BeginChild "##about" 0 aboutH True ]
                 ++ uiTextFull aboutText  -- up to 64 KB; one UIText kept 127 bytes
                 ++ [ EndChild
                    , HSplitter 16260 aboutH 8
                    ]
          -- Action buttons: own profile vs other profile
          actionButtons = if isOwnProfile
            then if editMode
              -- No Save when the About did not fit the box: there is nothing to save.
              then (if aboutFits then [ Button saveBtnId "Save", SameLine ] else [])
                ++ [ Button cancelBtnId "Cancel"
                   , SameLine
                   , Button closeBtnId "Close"
                   ]
              else [ Button editBtnId "Edit Profile"
                   , SameLine
                   , Button closeBtnId "Close"
                   ]
            else [ Button imBtnId "Message"
                 , SameLine
                 , Button payBtnId "Pay"
                 , SameLine
                 , Button tpOfferBtnId "TP Offer"
                 , Button addFriendBtnId "Add Friend"
                 , SameLine
                 , Button muteBtnId muteLabel
                 , SameLine
                 , Button closeBtnId "Close"
                 ]
      today <- utctDay <$> getCurrentTime
      picks <- guiGetProfilePicks gs
      -- Expanded descriptions belong to one avatar: a different profile opens collapsed.
      (expOwner, expSet0) <- readIORef (gsPickExpanded gs)
      let expSet = if expOwner == apAvatarId prof then expSet0 else Set.empty
      when (expOwner /= apAvatarId prof) $
        writeIORef (gsPickExpanded gs) (apAvatarId prof, Set.empty)
      -- (pick, More/Less slot, (cut?, description items)); slots count only cut picks.
      let pickRows = zip3 picks (scanl (\k (c, _) -> if c then k + 1 else k) 0 views) views
            where views = [ pickDescView (Set.member (ppPickId pp) expSet) (ppDesc pp) | pp <- picks ]
      writeIORef (gsPickMoreRowIds gs) (take W.pickMoreSpan [ ppPickId pp | (pp, _, (True, _)) <- pickRows ])
      let picksSection = if null picks then []
            else [ Separator
                 , ColorText "Picks:" 0.6 0.6 0.6
                 ] ++ concatMap (\(idx, (pp, slot, (cut, descCmds))) ->
                   let pickName = if T.null (ppName pp) then "(untitled)" else ppName pp
                       simLabel = if T.null (ppSimName pp) then "" else " @ " <> ppSimName pp
                       tpBtnId = 4230 + fromIntegral idx :: Word32
                       moreLabel = if Set.member (ppPickId pp) expSet then "Less" else "More"
                   in [ ColorText pickName 0.5 0.9 1.0
                      ] ++ (if T.null (ppSimName pp) then []
                            else [SameLine, ColorText simLabel 0.5 0.5 0.5
                                 , SameLine, Button tpBtnId ("TP##pk" <> T.pack (show idx))])
                      -- One-line preview, cut by BYTES on a whole character, "…" when cut;
                      -- a cut one gets More/Less, which shows the whole description (pickDescView).
                      ++ descCmds
                      ++ [ c | cut, slot < W.pickMoreSpan
                             , c <- [ SameLine
                                    , Button (fromIntegral (W.pickMore slot))
                                             (moreLabel <> "##pm" <> T.pack (show idx)) ] ]
                   ) (zip [0 :: Int ..] pickRows)
      -- Spawn at the cursor when a right-click asked for this profile, else leave
      -- the window where the user last put it. Consumed here so a later re-render
      -- does not keep yanking the window back to a stale cursor position.
      spawnAt <- readIORef (gsProfileSpawnAt gs)
      case spawnAt of
        Just _  -> writeIORef (gsProfileSpawnAt gs) Nothing
        Nothing -> pure ()
      -- Always (not FirstUseEver) for the spawn case: the Profile window usually
      -- already exists, and FirstUseEver would silently never move it. The flag is
      -- consumed above, so only one rebuild emits Always -- the UI-resubmit replays
      -- it for a few frames, which is harmless because it re-pins to a FIXED
      -- coordinate rather than to a live cursor.
      let posCmd = case spawnAt of
            Just (sx, sy) -> SetWindowPosAlways sx sy
            Nothing       -> SetWindowPos 350 200
      return $ [ posCmd
             , SetWindowSize 440 620   -- owner 09-27: roomier default (About pane 260 px + splitter)
             , PanelSpec.panelWindowCommand "Profile"
             ] ++ picCmds ++
             [ ColorText (T.pack (apName prof)) 0.5 0.9 1.0
             ] ++ friendStatus ++
             [ Separator
             , TableBegin 0 "##profile_info" 2
             , TableNextCol, ColorText "Born" 0.6 0.6 0.6
             , TableNextCol, UIText (T.pack (ProfileEdit.bornOnLabel today (apBornOn prof)))
             , TableNextCol, ColorText "Partner" 0.6 0.6 0.6
             , TableNextCol, UIText (T.pack partnerName)
             , TableNextCol, ColorText "Account" 0.6 0.6 0.6
             , TableNextCol, UIText (T.pack (profileFlagsStr (apFlags prof)))
             , TableEnd
             , Separator
             ] ++ aboutSection
            ++ picksSection ++
             [ Separator
             ] ++ actionButtons ++
             [ EndWindow
             ]

-- | Interpret avatar profile flags.
profileFlagsStr :: Word32 -> String
profileFlagsStr flags =
  let payment = if flags .&. 0x04 /= 0 then "Payment info on file"
                else if flags .&. 0x08 /= 0 then "Payment info used"
                else "No payment info"
      identified = if flags .&. 0x01 /= 0 then ", Identified" else ""
  in payment ++ identified

-- | Minimap panel: top-down 2D view of the region with avatar dots.
-- Enhanced with friend highlighting, name labels, zoom, and compass.
-- Button IDs: 7501 = zoom in, 7502 = zoom out, 7503 = toggle labels
renderMinimap :: GUIState -> PanelContext -> IO [UICmd]
renderMinimap gs ctx = do
  avatars <- readIORef (gsNearby gs)
  youIdx <- readIORef (gsNearbyYouIdx gs)
  friends <- readIORef (gsFriends gs)
  zoom <- readIORef (gsMinimapZoom gs)
  showLabels <- readIORef (gsMinimapLabels gs)
  let mapSize = 150.0 :: Float    -- pixels
      cx = mapSize / 2             -- circle center X
      cy = mapSize / 2             -- circle center Y
      radius = mapSize / 2         -- circle radius
      -- Zoom: 1.0 = full region (256m), 2.0 = half region centered on camera
      visRange = 256.0 / zoom     -- meters visible
      (camX, camY, _camZ) = pcCamPos ctx
      (fwdX, fwdY, _fwdZ) = pcCamFwd ctx
      -- When zoomed, center on camera; at zoom 1.0, show full region
      originX = if zoom > 1.0 then camX - visRange / 2 else 0
      originY = if zoom > 1.0 then camY - visRange / 2 else 0
      toMapX wx = (wx - originX) * (mapSize / visRange)
      toMapY' wy = mapSize - (wy - originY) * (mapSize / visRange)
      -- Circular background: border ring + dark fill
      bgCmds = [ DrawCircleFilled cx cy (radius + 1.5) 0.25 0.35 0.25  -- border ring
               , DrawCircleFilled cx cy radius 0.08 0.10 0.08           -- dark fill
               ]
      -- Range rings instead of grid lines (more radar-like)
      ringStep = 64.0 :: Float  -- meters per ring
      metersToPixels m = m * (mapSize / visRange)
      ringCmds = concatMap (\dist ->
        let ringR = metersToPixels dist
        in if ringR > 2 && ringR < radius
           then [ DrawCircleFilled cx cy (ringR + 0.5) 0.15 0.20 0.15  -- outer
                , DrawCircleFilled cx cy (ringR - 0.5) 0.08 0.10 0.08  -- inner (redraw bg)
                ]
           else []
        ) [ringStep, ringStep * 2 .. visRange]
      -- Crosshair lines through center
      crossCmds = [ DrawLine (cx - radius) cy (cx + radius) cy 0.12 0.16 0.12
                  , DrawLine cx (cy - radius) cx (cy + radius) 0.12 0.16 0.12
                  ]
      -- Compass: N/S labels
      compassCmds =
        [ ColorText "N" 0.4 0.6 0.4
        , ColorText "S" 0.4 0.4 0.4
        ]
      -- Circular bounds check
      inCircle x y dotR = let dx = x - cx; dy = y - cy
                          in dx * dx + dy * dy <= (radius - dotR) * (radius - dotR)
      -- Avatar dots with friend coloring and name labels
      friendUUIDs = Map.keysSet friends
      avDotsAndLabels = concatMap (\(i, av) ->
        let x = toMapX (naX av)
            y = toMapY' (naY av)
            isYou = i == youIdx
            isFriend = Set.member (T.unpack (naUUID av)) friendUUIDs
            (r, g, b) | isYou    = (0.2, 1.0, 0.2)   -- green = you
                       | isFriend = (0.4, 0.7, 1.0)   -- blue = friend
                       | otherwise = (1.0, 0.8, 0.2)  -- yellow = other
            dotR = if isYou then 4.0 else 3.0
            visible = inCircle x y dotR
            dot = if visible then [DrawCircleFilled x y dotR r g b] else []
            -- Short name label (first 8 chars)
            label = if showLabels && visible && not isYou
                    then [ColorText (T.take 8 (naName av)) r g b]
                    else []
        in dot ++ label
        ) (zip [0..] avatars)
      -- Camera position + facing direction line (clipped to circle)
      myX = toMapX camX
      myY = toMapY' camY
      lineLen = 20.0 :: Float
      rawEndX = myX + fwdX * lineLen
      rawEndY = myY - fwdY * lineLen  -- flip Y
      -- Clip endpoint to circle if needed
      (endX, endY) = let dx = rawEndX - cx; dy = rawEndY - cy
                         dist = sqrt (dx * dx + dy * dy)
                     in if dist > radius
                        then (cx + dx * radius / dist, cy + dy * radius / dist)
                        else (rawEndX, rawEndY)
      viewLine = if inCircle myX myY 0
                 then [DrawLine myX myY endX endY 0.4 1.0 0.4]
                 else []
      -- Region name + count overlay
      regionLabel = if T.null (pcRegionName ctx) then "Minimap" else pcRegionName ctx
      countLabel = T.pack (show (length avatars)) <> " nearby"
      posLabel = T.pack $ "(" ++ show (round camX :: Int) ++ ", "
                              ++ show (round camY :: Int) ++ ")"
      parcelLabel = pcParcelName ctx
      zoomLabel = if zoom >= 2.0 then T.pack (show (round visRange :: Int) ++ "m")
                  else "256m"
  return $ [ PanelSpec.panelWindowCommand "Minimap"
           , ColorText regionLabel 0.7 0.7 0.7
           , SameLine
           , ColorText countLabel 0.5 0.5 0.5
           , Button 7501 "+"
           , SameLine, Button 7502 "-"
           , SameLine, ColorText zoomLabel 0.4 0.4 0.4
           , SameLine, Button 7503 (if showLabels then "Lbl" else "---")
           -- Emitted BEFORE the draws (same as WorldMap): it reserves the canvas below
           -- the header row and the engine anchors the absolute draws to that rect.
           -- Emitted after them, the radar anchored to the window's top-left and
           -- painted over the title bar, the header row and the first rows.
           , MapClickArea 7500 mapSize mapSize  -- double-click to teleport
           ]
        ++ bgCmds ++ ringCmds ++ crossCmds ++ avDotsAndLabels ++ viewLine
        ++ compassCmds
        ++ [ Separator
           , ColorText posLabel 0.5 0.5 0.5
           ] ++ (if T.null parcelLabel then []
                 else [SameLine, ColorText (" " <> T.take 20 parcelLabel) 0.4 0.5 0.4])
        ++ [ SameLine, ColorText " (dbl-click to TP)" 0.4 0.4 0.5
           , EndWindow]

-- | World map panel: delegates to Viewer.GUI.WorldMap for full rendering.
-- Buttons: 18000-18006 (zoom/pan), 18010-18011 (search), 18100 (map click area)
--
-- G5 M1 (2026-12-13): it used to open at 540 x 660 in the top-left corner, over the Panels column,
-- with a fixed 500 x 500 canvas clipped by the window. Now, when it is not in a dock, it is placed in
-- the middle of the viewport at a size taken from the screen (the Preferences / People rule:
-- forced once per geometry change, then the owner's to move), its minimum size is that size (so the
-- canvas is never clipped), and the canvas fills it. M4: "You" is our AVATAR's position, the same
-- source as the status bar (gsCamPosCache, legacy name), not the camera's.
-- PIN class: PIN_RENDER (view code).
renderWorldMap :: GUIState -> PanelContext -> IO [UICmd]
renderWorldMap gs ctx = do
  avatars <- readIORef (gsNearby gs)
  youIdx  <- readIORef (gsNearbyYouIdx gs)
  avPos   <- readIORef (gsCamPosCache gs)
  (s, placed) <- viewportPlacement gs ctx "WorldMap" 2018 900 860
  case placed of
    Nothing -> renderWorldMapPanel gs s mapDefaultCanvas (pcRegionHandle ctx) (pcRegionName ctx) avPos avatars youIdx
    Just rect@(_, _, w, h) -> do
      cmds <- renderWorldMapPanel gs s (worldMapCanvasFor s w h) (pcRegionHandle ctx) (pcRegionName ctx) avPos avatars youIdx
      placeViewportWindow gs "WorldMap" s rect (SetWindowMinSize w h : cmds)

-- | G5 (2026-12-13): where a floating panel opens when it is NOT in a dock: the middle of the viewport,
-- (desiredW x desiredH) x the UI scale, clamped to the band between the status bar and the bottom bar
-- (the rule Preferences and People already use). It keeps a new window off the docked Panels column
-- (L5: the Landmarks window opened partly behind it; M1: the map opened in the top-left over it).
-- Nothing when the panel sits in a quarter slot or a native dock: the dock owns that rectangle.
-- Returns the clamped UI scale too. PIN class: PIN_RENDER (reads state + two engine getters).
viewportPlacement :: GUIState -> PanelContext -> Text -> Word32 -> Float -> Float
                  -> IO (Float, Maybe (Float, Float, Float, Float))
viewportPlacement gs ctx name winId desiredW desiredH = do
  scale <- statusScale <$> readIORef (gsUiScale gs)
  top <- getWorkAreaTop
  measured <- getStatusHeight
  panels <- readIORef (gsPanelOpen gs)
  session <- statusSessionKnown <$> readIORef (gsOurAgentId gs)
  layout <- readIORef (gsDockLayout gs)
  nativeDocked <- elem winId <$> getDockedPanelIds
  let statusShown = session && Map.findWithDefault False "StatsBar" panels
      toolbar = if Map.findWithDefault False "Toolbar" panels then stripHeight 23 (1.5 * scale) else 0
      y = top + statusDockReserve statusShown scale measured + 10
      rect = viewportWindowRect scale desiredW desiredH (pcWinWidth ctx) y (pcWinHeight ctx - toolbar)
      docked = nativeDocked || isJust (findSlotForPanel layout name)
  pure (scale, if docked then Nothing else Just rect)

-- | Standalone Environment panel — day/night time-of-day presets. A discoverable
-- home for the controls that also live in Preferences > Graphics > Environment
-- (yeuph 2026-07-04). Buttons 19090-19094 reuse the existing gsSkyPreset handler.
renderEnvironmentPanel :: GUIState -> IO [UICmd]
renderEnvironmentPanel gs = do
  skyPreset <- readIORef (gsSkyPreset gs)
  return
    [ PanelSpec.panelWindowCommand "Environment"
    , UIText "Time of Day"
    , if skyPreset == 0 then ColorButton 19090 "Auto" 0.2 0.5 0.2 else Button 19090 "Auto"
    , Tooltip "Server-driven day/night cycle (region time)"
    , SameLine, if skyPreset == 1 then ColorButton 19091 "Sunrise" 0.5 0.4 0.2 else Button 19091 "Sunrise"
    , SameLine, if skyPreset == 2 then ColorButton 19092 "Midday" 0.5 0.5 0.2 else Button 19092 "Midday"
    , if skyPreset == 3 then ColorButton 19093 "Sunset" 0.5 0.35 0.2 else Button 19093 "Sunset"
    , SameLine, if skyPreset == 4 then ColorButton 19094 "Midnight" 0.2 0.2 0.4 else Button 19094 "Midnight"
    , EndWindow
    ]

-- | Preferences panel: graphics, audio, chat settings.
-- Button IDs: 19000-19099
-- | #7 (2026-09-12): the docked Preferences panel (Ctrl+R). Thin wrapper over the
-- shared tab body; keeps the resizable/dockable window head + trailing EndWindow.
renderPreferences :: GUIState -> IO [UICmd]
renderPreferences gs = do
  inner <- renderPreferencesInner gs 19000 "##prefs_tabs"
  scale <- statusScale <$> readIORef (gsUiScale gs)
  (winW,winH) <- readIORef (gsWindowSize gs)
  top <- getWorkAreaTop
  measured <- getStatusHeight
  panels <- readIORef (gsPanelOpen gs)
  session <- statusSessionKnown <$> readIORef (gsOurAgentId gs)
  layout <- readIORef (gsDockLayout gs)
  let statusShown = session && Map.findWithDefault False "StatsBar" panels
      toolbar = if Map.findWithDefault False "Toolbar" panels then stripHeight 23 (1.5*scale) else 0
      y = top + statusDockReserve statusShown scale measured + 10
      rect = viewportWindowRect scale 520 680 winW y (winH-toolbar)
      commands = [SetWindowSize (520*scale) 0,PanelSpec.panelWindowCommand "Preferences"] ++ inner ++ [EndWindow]
  case findSlotForPanel layout "Preferences" of
    Just _ -> pure commands -- existing dock placement owns this rectangle
    Nothing -> placeViewportWindow gs "Preferences" scale rect commands

-- | #7 (2026-09-12): centered Preferences overlay (Ctrl+P). Same tab body as the
-- docked panel above (so the two never drift), but with a DISTINCT window id, a
-- DISTINCT close-button id (2062, routed in processUIEvents to clear
-- gsPrefsCenteredOpen), a DISTINCT tab-bar/tab-item id base (19200) so ImGui ids
-- never collide when both surfaces are open at once. On each open, start at a
-- centered quarter-screen area; subsequent frames leave dragging/resizing alone.
renderPreferencesCentered :: GUIState -> Float -> Float -> IO [UICmd]
renderPreferencesCentered gs winW winH = do
  inner <- renderPreferencesInner gs 19200 "##prefs_tabs_centered"
  pure $ [ CenterWindowOnAppearance
         , SetWindowSizeOnAppearance (winW / 2) (winH / 2)
         , BeginWindowClose 2062 "Preferences##hs_centered"
         ] ++ inner ++ [ EndWindow ]

-- | Shared Preferences tab body. Parameterized by the tab-bar/tab-item id base
-- (19000 docked, 19200 centered) and the tab-bar label so the docked and centered
-- variants emit distinct ImGui ids from a single source of truth. Content-widget
-- ids (sliders/checkboxes/buttons) are deliberately shared: they are window-scoped
-- in ImGui and route to the same handlers, so editing a setting in either surface
-- updates the same state.
renderPreferencesInner :: GUIState -> Word32 -> Text -> IO [UICmd]
renderPreferencesInner gs tabBase tabLabel = do
  crashOn <- crashConsentAllowed
  betaRows <- autoUpdateRows
  matRows <- maturityRows
  drawDist <- readIORef (gsDrawDistance gs)
  skyPreset <- readIORef (gsSkyPreset gs)
  uiTheme <- readIORef (gsUiTheme gs)
  uiFrost <- readIORef (gsUiFrost gs)
  uiScaleSel <- readIORef (gsUiScale gs)  -- #10 current UI scale (for prefs button highlight)
  soundMuted <- readIORef (gsWorldSoundMuted gs)
  musicMuted <- readIORef (gsParcelMusicMuted gs)
  chatFilter <- readIORef (gsChatFilter gs)
  showTs <- readIORef (gsShowTimestamps gs)
  busyOn <- readIORef (gsBusyMode gs)
  toastDur <- readIORef (gsToastDuration gs)
  chatLogOn <- readIORef (gsChatLogEnabled gs)
  autoDecGrp <- readIORef (gsAutoDeclineGroupInvites gs)
  chatOverlay <- readIORef (gsChatOverlay gs)
  chatOvlLines <- readIORef (gsChatOverlayLines gs)
  ssaoOn <- readIORef (gsSSAOEnabled gs)
  ssaoQual <- readIORef (gsSSAOQuality gs)
  -- MAT S3 "Sharp material maps": the saved choice + what Auto picks on this GPU.
  sharpMapsSel <- readIORef (gsSharpMaps gs)
  sharpMapsHeap <- mapSharpHeapMB
  let autoMapsLabel = (if mapSharpAutoForHeapMB sharpMapsHeap then "Auto (On)" else "Auto (Off)") :: T.Text
      -- OPENGIRL_MAP_SHARP=0/1 fixes the mode for the run: say so, or the buttons look dead.
      sharpMapsEnvNote = case mapSharpEnvOverride of
        Nothing -> []
        Just on -> [ ColorText (if on then "  Fixed to On for this run by a test setting (OPENGIRL_MAP_SHARP); the buttons apply once it is removed."
                                      else "  Fixed to Off for this run by a test setting (OPENGIRL_MAP_SHARP); the buttons apply once it is removed.")
                               1.0 0.7 0.25 ]
  -- 2026-09-14: the shadow-quality read moved with slider 19044 to
  -- renderAdvancedGraphicsPanel; the Graphics tab no longer needs it.
  rtShad <- readIORef (gsRTShadowsEnabled gs)
  rtRefl <- readIORef (gsRTReflectionsEnabled gs)
  upscaleOn <- readIORef (gsUpscaleEnabled gs)
  upscaleSharp <- readIORef (gsUpscaleSharpness gs)
  renderRes <- readIORef (gsRenderResolution gs)
  windowed <- readIORef (gsWindowedMode gs)
  displayExtent <- readIORef (gsWindowSize gs)
  masterVol <- readIORef (gsMasterVolume gs)
  musicVol <- readIORef (gsMusicVolume gs)
  sfxVol <- readIORef (gsSfxVolume gs)
  -- One-shot: a status-bar sound/music right-click sets this to jump to the
  -- Audio tab. Consume it here so it forces selection for exactly one frame
  -- (otherwise SetSelected every frame would lock the user on the Audio tab).
  forceAudio <- readIORef (gsPrefsForceAudio gs)
  when forceAudio $ writeIORef (gsPrefsForceAudio gs) False
  -- 2026-09-13: the avatar budget + name-tag reads moved with their widgets to
  -- renderAvatarsPanel; nothing in this tab consumes them any more.
  let resChoices = [minBound .. maxBound] :: [RenderResolution]   -- Native, 1440p, 1080p, 720p (combo index = fromEnum)
      resLabel choice =
        let (w, h) = renderResolutionExtent displayExtent choice
            name = case choice of
              RenderNative | h >= 2160  -> "4K / Native"
              _                         -> T.pack (renderResolutionName choice)
        in name <> " (" <> T.pack (show w) <> " x " <> T.pack (show h) <> ")"
      resIndex = renderResolutionIndex renderRes
      resItems = zipWith (\idx choice ->
          ComboItem 19045 (resLabel choice) idx (choice == renderRes)) [0..] resChoices
  -- NAMED-2: emit ONLY the active tab's body (the live renderer stacked all six).
  -- forceAudio jumps to Audio (tab 1) and is persisted so the jump sticks. TabItem
  -- selected flags stay False except the forceAudio one-shot, so ImGui owns click
  -- selection (no every-frame force-select blink).
  savedTab <- readIORef (gsPrefsActiveTab gs)
  when forceAudio $ writeIORef (gsPrefsActiveTab gs) 1
  let activeTab = if forceAudio then 1 else savedTab
  -- [DISKGUARD-UI] the free-disk guard's LAST reading, read only while the Network tab shows it: one tryReadMVar and
  -- one IORef read, no file-system call (PIN_RENDER; the cache writers force the reading, this thread only reads it).
  diskShow <- if activeTab == 5 then DCC.diskGuardShow else pure DCC.DGNotRead
  let diskPaused = case diskShow of { DCC.DGRead v -> not (DCC.dgvAdmit v); _ -> False }
  return $ [ -- Graphics tab
             TabBarBegin tabBase tabLabel
           , TabItem (tabBase + 1) "Graphics" False
           ] ++ (if activeTab == 0 then
           [ UIText "UI Theme"
           , if uiTheme == 0 then ColorButtonWrap 19060 "CaliGirl" 0.86 0.31 0.59 else ButtonWrap 19060 "CaliGirl"
           , SameLine, if uiTheme == 1 then ColorButtonWrap 19061 "CottageGirl" 0.74 0.50 0.27 else ButtonWrap 19061 "CottageGirl"
           , SameLine, if uiTheme == 2 then ColorButtonWrap 19062 "GothGirl" 0.90 0.70 0.30 else ButtonWrap 19062 "GothGirl"
           , ColorText "  Live theme; your choice is saved for next launch" 0.5 0.5 0.5
           , Separator
           , SliderFloatInt 19180 "UI Frosted Glass (%)" uiFrost 0 20
           , Tooltip "All panels including Engine. 0% disables the blur pass. Saved for next launch."
           , Separator
           , UIText "UI Scale"
           , if abs (uiScaleSel - 0.5)  < 0.01 then ColorButtonWrap 19063 "0.5x"  0.90 0.70 0.30 else ButtonWrap 19063 "0.5x"
           , SameLine, if abs (uiScaleSel - 0.75) < 0.01 then ColorButtonWrap 19064 "0.75x" 0.90 0.70 0.30 else ButtonWrap 19064 "0.75x"
           , SameLine, if abs (uiScaleSel - 1.0)  < 0.01 then ColorButtonWrap 19065 "1x"    0.90 0.70 0.30 else ButtonWrap 19065 "1x"
           , SameLine, if abs (uiScaleSel - 1.5)  < 0.01 then ColorButtonWrap 19066 "1.5x"  0.90 0.70 0.30 else ButtonWrap 19066 "1.5x"
           , SameLine, if abs (uiScaleSel - 2.0)  < 0.01 then ColorButtonWrap 19067 "2x"    0.90 0.70 0.30 else ButtonWrap 19067 "2x"
           , ColorText "  Text + controls; windows adapt to the available space. Saved for next launch." 0.5 0.5 0.5
           , Separator
           , SliderFloat 6001 "Draw Distance" drawDist 16 512
           , UIText "Presets:"
           , SameLine, ButtonWrap 19030 "Low (64m)"
           , SameLine, ButtonWrap 19031 "Med (128m)"
           , SameLine, ButtonWrap 19032 "High (256m)"
           , SameLine, ButtonWrap 19033 "Ultra (512m)"
           , Separator
           , UIText "Render Resolution"
           , SameLine, Checkbox 19046 "Windowed" windowed
           , ComboBeginPreview 19045 (resLabel renderRes) resIndex
           ] ++ resItems ++
           [ ComboEnd
           , ColorText "  Renders the scene at the chosen height and upscales to your display." 0.5 0.5 0.5
           , ColorText "  Lower = faster on weak graphics cards, softer image." 0.5 0.5 0.5
           , ColorText "  Applies live; saved for next launch. Uncheck Windowed for fullscreen." 0.5 0.5 0.5
           , ColorText "  Windowed mode reduces performance" 1.0 0.7 0.25
           -- 2026-09-13 (owner): the avatar options MOVED to the "Avatars" panel
           -- (slider 6002 + checkbox 19068, same ids, same handlers). The Graphics
           -- tab keeps only the button that opens it, at the bottom next to Camera.
           , Separator
           , UIText "Environment"
           , if skyPreset == 0 then ColorButton 19090 "Auto" 0.2 0.5 0.2 else Button 19090 "Auto"
           , Tooltip "Server-driven day/night cycle"
           , SameLine, if skyPreset == 1 then ColorButton 19091 "Sunrise" 0.5 0.4 0.2 else Button 19091 "Sunrise"
           , SameLine, if skyPreset == 2 then ColorButton 19092 "Midday" 0.5 0.5 0.2 else Button 19092 "Midday"
           , SameLine, if skyPreset == 3 then ColorButton 19093 "Sunset" 0.5 0.35 0.2 else Button 19093 "Sunset"
           , SameLine, if skyPreset == 4 then ColorButton 19094 "Midnight" 0.2 0.2 0.4 else Button 19094 "Midnight"
           , Separator
           -- 2026-09-13 (owner): "Show avatar name tags" (19068) MOVED to the Avatars panel.
           , Separator
           , UIText "Ambient Occlusion"
           , Checkbox 19034 "SSAO" ssaoOn
           , SliderFloat 19035 "SSAO Quality" (fromIntegral ssaoQual) 0 2
           , ColorText (case ssaoQual of 0 -> "  Low"; 1 -> "  Medium"; _ -> "  High") 0.5 0.5 0.5
           -- MAT S3 (2026-10-30; owner 10-29 "L1 OK" + the switch, default picked from the
           -- GPU): bump and shine maps at 2 texels per pixel (On) or 1 (Off). Auto = On from
           -- a 7,500 MB card up (Viewer.MapSharp.mapSharpAutoForHeapMB).
           , Separator
           , UIText "Sharp Material Maps"
           , if sharpMapsSel == 0 then ColorButton 19190 autoMapsLabel 0.2 0.5 0.2 else Button 19190 autoMapsLabel
           , Tooltip "Chosen from your graphics card: On with about 8 GB of video memory or more, Off below that."
           , SameLine, if sharpMapsSel == 1 then ColorButton 19191 "On" 0.2 0.5 0.2 else Button 19191 "On"
           , Tooltip "Bump and shine maps load as sharp as the color texture. Uses more video memory."
           , SameLine, if sharpMapsSel == 2 then ColorButton 19192 "Off" 0.2 0.5 0.2 else Button 19192 "Off"
           , Tooltip "Bump and shine maps load one step softer than color. Saves video memory; lighting and shine still show."
           , ColorText "  Applies as textures load; a teleport applies it to everything. Saved for next launch." 0.5 0.5 0.5
           ] ++ sharpMapsEnvNote ++
           -- 2026-09-14 (owner ruling): the SHADOW-QUALITY SLIDER (19044, added
           -- 2026-08-04) MOVED to Advanced Graphics > Shadows, to sit next to the new
           -- caster-distance knobs -- same id, same handler, same state owner, exactly
           -- the way slider 6002 and checkbox 19068 moved to the Avatars panel on
           -- 2026-09-13. A "Shadows" heading in two different places is precisely the
           -- clutter the ruling asked us to stop making.
           [ Separator
           , UIText "Ray Tracing"
           , ColorText "RT Shadows (not yet available)" 0.5 0.5 0.5
           , ColorText "RT Reflections (not yet available)" 0.5 0.5 0.5
           , Separator
           , UIText "Vendor Upscaling"
           , ColorText "  Temporal/SDK backends are not integrated; render scaling above is spatial." 0.5 0.5 0.5
           ] ++ cameraOpenButton ++ [SameLine] ++ avatarsOpenButton
             ++ collisionCameraOpenButton ++ advancedGraphicsOpenButton
           else []) ++
           [ TabItemEnd
           , TabItem (tabBase + 2) "Audio" forceAudio
           ] ++ (if activeTab == 1 then
           [ UIText "Volume"
           , SliderFloat 19130 "Master" masterVol 0.0 1.0
           , ColorText "  Overall gain (music + sound effects)" 0.5 0.5 0.5
           , SliderFloat 19131 "Music" musicVol 0.0 1.0
           , ColorText "  Parcel streaming music, relative to Master" 0.5 0.5 0.5
           , SliderFloat 19132 "Sound Effects" sfxVol 0.0 1.0
           , ColorText "  World/positional one-shot sounds, relative to Master" 0.5 0.5 0.5
           , Separator
           , Checkbox 19010 "Mute World Sounds" soundMuted
           , ColorText "  Positional sounds, collisions, footsteps" 0.5 0.5 0.5
           , Separator
           , Checkbox 19011 "Mute Parcel Music" musicMuted
           , ColorText "  Streaming music from parcel media" 0.5 0.5 0.5
           ] else []) ++
           [ TabItemEnd
           -- Chat tab
           , TabItem (tabBase + 3) "Chat" False
           ] ++ (if activeTab == 2 then
           [ UIText "Chat Type Filter"
           , ButtonStrip 4
           , if chatFilter == 0 then ColorButton 19020 "All" 0.15 0.55 0.15 else Button 19020 "All"
           , SameLine, if chatFilter == 1 then ColorButton 19021 "Say" 0.15 0.55 0.15 else Button 19021 "Say"
           , SameLine, if chatFilter == 2 then ColorButton 19022 "Shout" 0.15 0.55 0.15 else Button 19022 "Shout"
           , SameLine, if chatFilter == 3 then ColorButton 19023 "Whisper" 0.15 0.55 0.15 else Button 19023 "Whisper"
           , Separator
           , Checkbox 19024 "Show Timestamps" showTs
           , Separator
           , Checkbox 19040 "Auto-log Chat to File" chatLogOn
           , ColorText "  Saves to chat_YYYY-MM-DD.log daily" 0.5 0.5 0.5
           , Separator
           , Checkbox 19080 "Chat Overlay Bar" chatOverlay
           , ColorText "  Compact chat bar at bottom of screen" 0.5 0.5 0.5
           , SliderFloat 19081 "Overlay Lines" (fromIntegral chatOvlLines) 3 20
           ] else []) ++
           [ TabItemEnd
           -- Notifications tab
           , TabItem (tabBase + 4) "Notify" False
           ] ++ (if activeTab == 3 then
           [ SliderFloat 19025 "Toast Duration (s)" toastDur 2 30
           ] else []) ++
           [ TabItemEnd
           -- Privacy tab
           , TabItem (tabBase + 5) "Privacy" False
           ] ++ (if activeTab == 4 then
           matRows ++
           [ Separator
           , Checkbox 19026 "Busy Mode" busyOn
           , ColorText "  Auto-respond to IMs when enabled" 0.5 0.5 0.5
           -- [DEAD-SET] Away Mode, Auto-AFK, Chat Font Scale, Max Bandwidth and Auto-decline Object Inventory have no row
           -- until something behind them works; their values are still loaded and saved.
           , Separator
           , Checkbox 19042 "Auto-decline Group Invitations" autoDecGrp
           , ColorText "  Decline group invitations automatically" 0.5 0.5 0.5
           -- [IMPORT] offer the first-launch "bring over from another viewer" window again
           , Separator
           , Button 19150 "Bring things over from another viewer"
           , ColorText "  Logs, teleport history, favorites. Offered at the login screen next start." 0.5 0.5 0.5
           -- [CRASHBUNDLE] BETA row 6: the crash-report consent (Viewer.GUI.CrashConsent handles the toggle)
           , Separator
           , Checkbox consentIdPref "Send Crash Reports" crashOn
           , ColorText "  After a crash, make a report on this PC: dump with text blanked, diagnostic log lines" 0.5 0.5 0.5
           ] else []) ++
           [ TabItemEnd
           -- Network tab
           , TabItem (tabBase + 6) "Network" False
           ] ++ (if activeTab == 5 then
           betaRows ++
           [ Separator
             -- [DISKGUARD-UI] read-only: what the free-disk guard last saw (texture + mesh cache)
           , ColorText "Disk Cache:" 0.8 0.8 0.8
           , if diskPaused
               then ColorText (T.pack ("  " ++ DCC.diskGuardLine diskShow)) 1.0 0.65 0.3
               else ColorText (T.pack ("  " ++ DCC.diskGuardLine diskShow)) 0.6 0.6 0.6
           , ColorText "  From the last free-space check, taken while new downloads are saved." 0.5 0.5 0.5
           , Separator
           , ColorText "Keyboard Shortcuts:" 0.8 0.8 0.8
           , ColorText "  ESC — Menu     | ESC ESC — asks to log out (ESC or Enter there: log out)" 0.6 0.6 0.6
           , ColorText "  Enter  — Focus chat input" 0.6 0.6 0.6
           , ColorText "  F — Toggle fly" 0.6 0.6 0.6
           , ColorText "  Ctrl+I — Inventory | Ctrl+T — IMs" 0.6 0.6 0.6
           , ColorText "  Ctrl+F — Search    | Ctrl+L — Landmarks" 0.6 0.6 0.6
           , ColorText "  Ctrl+M — Minimap   | Ctrl+R — Preferences" 0.6 0.6 0.6
           , ColorText "  Ctrl+U — Music     | Ctrl+H — Chat" 0.6 0.6 0.6
           , ColorText "  Ctrl+P — Preferences (centered)" 0.6 0.6 0.6
           ] else []) ++
           [ TabItemEnd
           , TabBarEnd
           , Separator
           , Button 19071 "Save Now"
           , Tooltip "Save all preferences to disk immediately"
           , SameLine
           , Button 19070 "Reset to Defaults"
           , Tooltip "Reset all preferences to factory defaults"
           ]

-- | IM panel: inbox list + floating conversation windows.
-- The IM panel shows all conversations with "Open" buttons.
-- Opened conversations render as independent floating windows.
-- | Sort IM sessions by message count descending (consistent with tab rendering).
imSorted :: Map.Map BS.ByteString IMSession -> [(BS.ByteString, IMSession)]
imSorted sessions = sortBy (\(_, a) (_, b) ->
  compare (Seq.length (isMessages b)) (Seq.length (isMessages a)))
  (Map.toList sessions)

renderIM :: GUIState -> IO [UICmd]
renderIM gs = do
  guiRetitleGroupSessions gs
  sessions <- readIORef (gsIMSessions gs)
  boxes <- chatBoxes (Map.keys sessions)
  activeTab <- readIORef (gsActiveIMTab gs)
  scale <- readIORef (gsUiScale gs)
  let placed = uncurry SetWindowPos (panelCascadePos 2009) : chatWindowSize scale (540, 600) (380, 500)
  if Map.null sessions
    then return $ placed ++
                [ PanelSpec.panelWindowCommand "IM"
                , ColorText "No conversations yet" 0.5 0.5 0.5
                , UIText "IMs and group chat invitations will appear here."
                , EndWindow
                ]
    else do
      friends <- readIORef (gsFriends gs)
      imSearch <- readIORef (gsIMSearch gs)
      forceSelect <- readIORef (gsIMTabForceSelect gs)
      when forceSelect $ writeIORef (gsIMTabForceSelect gs) False
      -- #1b: active-tab input height (last frame), for auto-grow child sizing.
      -- 0 (=> min reserve) when no valid tab is active.
      ihActiveIM <- case activeTab >>= (`Map.lookup` boxes) of
        Just box -> realToFrac <$> rendererGetInputHeight box
        Nothing  -> pure 0
      -- [IM-WHOSE] Every button and tab carries its conversation's slot, which is its own for the session: neither the
      -- order of the list (it follows the number of messages) nor a new conversation can turn a click on one into a
      -- click on another, and ImGui's tab state follows the conversation, too.
      slots <- guiIMSlots gs (Map.keys sessions)
      clearAsk <- readIORef (gsIMClearAsk gs)
      let -- Sort by message count descending (stable, no unread oscillation): the order on screen, nothing else.
          sessionList = sortBy (\(_, a) (_, b) ->
            compare (Seq.length (isMessages b)) (Seq.length (isMessages a)))
            (Map.toList sessions)
          totalUnread = sum [isUnread s | (_, s) <- sessionList]
          -- `imTitle` USED TO BE DEFINED HERE AND WAS NEVER REFERENCED (2026-08-02).
          -- Both renderIM branches pass the static "Messages  [Ctrl+T]##hs", so the
          -- Messages window title never carried a live count and GHC dropped this
          -- binding entirely — confirmed by grepping the linked exe: "###hs" was
          -- absent while "###grp_chat" was present. Recorded rather than silently
          -- deleted because the 2026-07-26 hunt's finding #10 cites this window as
          -- "titles carry live counts, so it pops out of its dock" — that half of
          -- #10 is WRONG for Messages (dead code); it is real for Group Chat, whose
          -- winTitle IS used. The live tab-label defect is at `stableLabel` below.
          -- Check if a partner UUID is online via friends list
          partnerOnline key = case Map.lookup (uuidToString (LLUUID key)) friends of
            Just fi -> fiOnline fi
            Nothing -> False
          -- Auto-select first tab if none selected
          currentTab = case activeTab of
            Just k | Map.member k sessions -> k
            _ -> fst (head sessionList)
          -- Horizontal tab bar for conversations
          tabBarCmds = [TabBarBegin 8500 "##im_tabs"]
                    ++ concatMap (\(key, sess) ->
            let name = isPartnerName sess
                unread = isUnread sess
                -- Only force-select on one-shot (new message arrival, user click)
                isSelected = forceSelect && key == currentTab
                grpPrefix = if isGroup sess then "[G] " else ""
                badge = if unread > 0
                        then " (" <> T.pack (show unread) <> ")"
                        else ""
                tabId = imNumber slots key W.IMTab
                msgCount = Seq.length (isMessages sess)
                lastMsg = case Seq.viewr (isMessages sess) of
                  Seq.EmptyR -> "No messages yet"
                  _ Seq.:> m  -> imFrom m <> ": " <> T.take 60 (imText m)
                countInfo = T.pack (show msgCount) <> " messages"
                onlineInfo = if not (isGroup sess) && partnerOnline key
                             then " (online)" else ""
                tipText = (if isGroup sess then "[Group] " else "") <> name
                       <> onlineInfo <> "\n" <> countInfo <> "\n" <> lastMsg
                -- bug-im-tabs-v2: ImGui hashes BeginTabItem label for internal
                -- tab identity. The badge segment (e.g. " (3)") changes when
                -- unread count changes, which makes ImGui see a "new" tab and
                -- drops its selection — falling back to the first tab and
                -- emitting TabChanged for it, which then clears THAT tab's
                -- unread, which changes ITS label, which drops selection
                -- again. That feedback loop is the frame-rate-tied
                -- oscillation yeuph reported on bug-im-tabs v1 (commit
                -- 5a1473bd). Fix: pin the ImGui-hashed ID portion to the
                -- partner-keyed stable tabId.
                --
                -- ⛔ 2026-08-02: the v2 fix used "##" and the comment here read
                -- "ImGui splits on ## — display = before, hash = after." THAT IS
                -- FALSE, and it made the fix a NO-OP for three months:
                --   "L##id"  -> displays "L", ID hashes the WHOLE string "L##id"
                --   "L###id" -> displays "L", ID hashes ONLY "id"
                -- Only "###" isolates the ID. The badge sits BEFORE the marker, so
                -- with "##" it stayed inside the hash and the loop described above
                -- kept running — which is exactly what yeuph reproduced today:
                -- self-sustaining oscillation with no input, stopping only once
                -- every session's unread hit 0. The mechanism was diagnosed
                -- correctly and the repair was wrong.
                stableLabel = grpPrefix <> name <> badge
                           <> "###im_tab_" <> T.pack (show tabId)
            -- Closable: yeuph 2026-08-02, "there's no way to close the messages ...
            -- they just kind of stay there indefinitely". The X emits TabClosed
            -- carrying this tab's number, i.e. the conversation's own slot.
            in [ TabItemClosable tabId stableLabel isSelected
               , Tooltip tipText
               , TabItemEnd
               ]
            ) sessionList
                    ++ [TabBarEnd]
          -- Search bar for filtering messages
          searchCmds = [ ColorText "Search:" 0.5 0.5 0.5, SameLine, filterBoxCmd 8600 ]
          searchLower = T.toLower imSearch
          -- Active conversation content
          activeSess = Map.lookup currentTab sessions
          contentCmds = case activeSess of
            Nothing -> [ColorText "Select a conversation" 0.5 0.5 0.5]
            Just sess ->
              let allMsgs = toList (isMessages sess)
                  filtered = if T.null imSearch then allMsgs
                             else filter (\m -> searchLower `T.isInfixOf` T.toLower (imFrom m)
                                             || searchLower `T.isInfixOf` T.toLower (imText m)) allMsgs
                  -- Limit to last 200 messages to avoid UICmd explosion
                  msgs = drop (max 0 (length filtered - 200)) filtered
                  msgLines = rowsOrNoMatches imSearch (null filtered && not (null allMsgs))
                                             (concatMap renderIMMsg msgs)   -- [INVSEARCH] F3
                  typingLine = if isTyping sess && not (isGroup sess)
                               then [ColorText (isPartnerName sess <> " is typing...") 0.5 0.5 0.7]
                               else []
                  scrollCmd = if isScrollBottom sess then [SetScrollY 999999.0] else []
                  btn = imNumber slots currentTab
                  msgCount = length msgs
                  totalCount = length allMsgs
                  msgCountText = if T.null imSearch
                    then T.pack (show msgCount) <> " msgs"
                    else T.pack (show msgCount) <> " of " <> T.pack (show totalCount) <> " msgs"
                  grpTag = if isGroup sess
                           then [ColorText "[Group] " 0.5 0.7 1.0, SameLine]
                           else []
                  onlineTag = if not (isGroup sess) && partnerOnline currentTab
                              then [ColorText "[Online] " 0.2 0.9 0.2, SameLine]
                              else []
                  muteLabel = if isMuted sess then "Unmute" else "Mute"
                  mutedTag = if isMuted sess
                             then [ColorText "[Muted] " 0.7 0.3  0.3, SameLine]
                             else []
                  -- P2P-only toolbar buttons: distinct TP request/offer, Profile
                  p2pButtons = if isGroup sess then []
                    else [ SameLine, ButtonWrap (btn W.IMRequestTP) "Request Teleport"
                         , Tooltip "Ask this resident to offer you a teleport"
                         , SameLine, ButtonWrap (btn W.IMOfferTP) "Offer Teleport"
                         , Tooltip "Offer teleport"
                         , SameLine, ButtonWrap (btn W.IMCamera) "Camera"
                         , Tooltip ("Move the orbit camera to " <> isPartnerName sess
                                    <> " (must be in this region)")
                         , SameLine, ButtonWrap (btn W.IMProfile) "Profile" ]
                  -- The counterpart's NAME, as its own line above the button row.
                  -- DOUBLE-click = orbit-focus, identical to left-clicking them in
                  -- the Nearby list (yeuph 2026-09-13). Rendered as a TextButton so
                  -- it still reads as a name (no button plate) while being a real
                  -- widget that can report the double-click. Single click is left
                  -- deliberately UNBOUND: the gesture emits two ButtonClicked before
                  -- the double-click event, and binding it would fire the action
                  -- twice. Group sessions get plain text — there is no one avatar.
                  -- A TextButton's ImGui id comes from its LABEL, so an empty
                  -- partner name would be a zero-width, unclickable widget.
                  nameLabel = if T.null (isPartnerName sess)
                              then "(unknown resident)" else isPartnerName sess
                  nameLine = if isGroup sess
                    then [ ColorText nameLabel 0.5 0.7 1.0 ]
                    else [ TextButton (btn W.IMName) nameLabel (-1) 0 0
                         , Tooltip ("Double-click to move the orbit camera to "
                                    <> nameLabel) ]
              in if isWindowOpen sess
              then nameLine ++
                   [ ColorText "This conversation is open in its own window."
                       0.6 0.6 0.6
                   , ButtonWrap (btn W.IMClose) "Dock back here"
                   , Tooltip "Close the floating window and show it in this panel"
                   ]
              else nameLine ++ grpTag ++ onlineTag ++ mutedTag
              ++ [ ColorText msgCountText 0.4 0.4 0.4 ]
              ++ imClearCmds (clearAsk == Just currentTab) btn nameLabel
              ++ [ SameLine, ButtonWrap (btn W.IMPopOut) "Pop Out"
                 , SameLine, ButtonWrap (btn W.IMSave) "Save"
                 , SameLine, ButtonWrap (btn W.IMMute) muteLabel
                 ] ++ p2pButtons ++
                 -- [IM-X] No X here: the one on the conversation's tab closes it.  This one sent the pop-out's "back into
                 -- the window", which does nothing for a conversation that is in the window.
                 [ BeginChild (guiConvChildLabel "##im_conv_" currentTab) 0 (negate (max (46 * scale) (ihActiveIM + 12))) False  -- #1b
                 ] ++ msgLines ++ typingLine ++ [UIText " "] ++ scrollCmd
                 -- Per-frame auto-follow. The child label is shared by every tab,
                 -- so a tab switch inherits the previous conversation's scroll
                 -- offset; the switch itself re-arms the one-shot above
                 -- (guiSetActiveIM*), and this keeps it pinned afterwards.
                 ++ [ ScrollFollowBottom ]
                 ++ [ EndChild
                    , Separator
                    , chatBoxLine boxes currentTab 4  -- #1b auto-grow (up to 4 rows)
                    ]
          headerText = T.pack (show (length sessionList)) <> " conversations"
                    <> if totalUnread > 0
                       then " (" <> T.pack (show totalUnread) <> " unread)"
                       else ""
      -- Clear scroll flag and unread for active tab
      case activeSess of
        Just sess | isScrollBottom sess || isUnread sess > 0 ->
          modifyIORef' (gsIMSessions gs) $
            Map.adjust (\s -> s { isScrollBottom = False, isUnread = 0 }) currentTab
        _ -> pure ()
      -- Also render any floating (popped out) windows
      -- POP-OUT WINS (2026-09-13). This used to exclude the active tab, so a
      -- popped-out conversation that was also the selected tab silently lost its
      -- floating window. The tab body now renders a stub for that case instead
      -- (see contentCmds), so exactly one surface draws any conversation.
      windowCmds <- concat <$> mapM (\(key, sess) ->
        if isWindowOpen sess
          then renderIMWindow gs boxes slots key sess
          else return []
        ) sessionList
      content <- numberLinks gs contentCmds
      let markAllBtn = if totalUnread > 0
                       then [SameLine, ButtonWrap 8950 "Mark All Read"]
                       else []
      return $ placed ++
               [ PanelSpec.panelWindowWithTitle "IM" ("Messages  [Ctrl+T]##hs")
               , ColorText headerText 0.6 0.6 0.6
               ] ++ markAllBtn ++
               [ Separator
               ] ++ tabBarCmds ++ searchCmds ++ content
               ++ [ EndWindow ]
               ++ windowCmds
  where
    findIdx key pairs = lookup key [(k, i) | (i, (k, _)) <- zip [0::Int ..] pairs]

-- | A pop-out's title. Its ImGui id is the conversation alone ("###"), never the unread count, the name or the place in
-- the list: with those in it, a message made a new window, which took the keyboard and lost its place. The name is cut so
-- that the id always fits the 127 bytes a title has, and a "##" in it can't end the visible title.
imWindowTitle :: Text -> Int -> BS.ByteString -> Text
imWindowTitle name unread key = clipUtf8 76 shown <> badge <> "###im_" <> convKeyText key
  where
    shown | "##" `T.isInfixOf` name || "#" `T.isSuffixOf` name = T.replace "#" "# " name
          | otherwise = name
    badge | unread > 0 = " (" <> T.pack (show (min 99999 unread)) <> ")"
          | otherwise  = ""

convKeyText :: BS.ByteString -> Text
convKeyText = T.pack . uuidToString . LLUUID

-- | [POPOUT-STAYS] The popped-out conversations alone, while Messages is closed: closing it is what people pop a
-- conversation out for. With Messages open 'renderIM' draws them, with the same slots.
renderPopOuts :: GUIState -> IO [UICmd]
renderPopOuts gs = do
  sessions <- readIORef (gsIMSessions gs)
  if not (any isWindowOpen sessions) then pure [] else do
    boxes <- chatBoxes (Map.keys sessions)   -- all of them, or the others lose their text
    slots <- guiIMSlots gs (Map.keys sessions)
    concat <$> sequence [ renderIMWindow gs boxes slots key sess
                        | (key, sess) <- Map.toList sessions, isWindowOpen sess ]

-- | Render a single IM conversation as its own floating window.
renderIMWindow :: GUIState -> ChatBoxes -> Map.Map BS.ByteString Int -> BS.ByteString -> IMSession -> IO [UICmd]
renderIMWindow gs boxes slots key sess = do
  scale <- readIORef (gsUiScale gs)
  clearAsk <- readIORef (gsIMClearAsk gs)
  let name = isPartnerName sess
      title = imWindowTitle name (isUnread sess) key
      btn = imNumber slots key
      closeId = btn W.IMClose
      slot = Map.findWithDefault 0 key slots
      allMsgs = toList (isMessages sess)
      msgs = drop (max 0 (length allMsgs - 200)) allMsgs
      msgRows = concatMap renderIMMsg msgs
      scrollCmd = if isScrollBottom sess then [SetScrollY 999999.0] else []
      grpTag = if isGroup sess then [ColorText "[Group]" 0.5 0.7 1.0, SameLine] else []
      -- Stagger window positions
      baseX = 520 + fromIntegral (slot `mod` 4) * 30 :: Float
      baseY = 100 + fromIntegral (slot `mod` 4) * 30 :: Float
  -- Clear scroll flag and unread count (window is visible = read)
  when (isScrollBottom sess || isUnread sess > 0) $
    modifyIORef' (gsIMSessions gs) $
      Map.adjust (\s -> s { isScrollBottom = False, isUnread = 0 }) key
  let typingLine = if isTyping sess && not (isGroup sess)
                   then [ColorText (isPartnerName sess <> " is typing...") 0.5 0.5 0.7]
                   else []
  let msgCountStr = T.pack (show (length msgs)) <> " msgs"
      -- The same numbers as in the docked tab. A popped-out session is skipped in the tab body (key /= currentTab
      -- there), so exactly one of the two surfaces emits these ids in any frame: no ImGui id clash.
      p2pButtons = if isGroup sess then [] else
        [ SameLine
        , ButtonWrap (btn W.IMRequestTP) "Request Teleport"
        , Tooltip "Ask this resident to offer you a teleport"
        , SameLine
        , ButtonWrap (btn W.IMOfferTP) "Offer Teleport"
        , Tooltip "Offer teleport"
        , SameLine
        , ButtonWrap (btn W.IMCamera) "Camera"
        , Tooltip ("Move the orbit camera to " <> name <> " (must be in this region)")
        ]
      -- Double-clickable name line, same contract as the docked tab.
      nameLabel = if T.null name then "(unknown resident)" else name
      nameLine = if isGroup sess
        then [ ColorText nameLabel 0.5 0.7 1.0 ]
        else [ TextButton (btn W.IMName) nameLabel (-1) 0 0  -- r<0 = theme text colour (contrast on every theme)
             , Tooltip ("Double-click to move the orbit camera to " <> nameLabel) ]
  msgLines <- numberLinks gs msgRows
  ihIM <- maybe (pure 0) (fmap realToFrac . rendererGetInputHeight) (Map.lookup key boxes)  -- #1b auto-grow input height (last frame)
  return $ SetWindowPos baseX baseY : chatWindowSize scale (420, 460) (320, 370) ++
           [
           -- Real title-bar [X] (yeuph 2026-09-13: "the panel itself doesn't
           -- have an X"). It emits the SAME close id as the inner X button
           -- below, which EventHandlers.imButtonClicked routes to
           -- guiCloseIMSession = un-pop, conversation kept.
             PanelSpec.panelWindowWithClose "IMPopout" closeId title
           ] ++ nameLine ++ grpTag ++
           [ ColorText msgCountStr 0.4 0.4 0.4 ] ++ imClearCmds (clearAsk == Just key) btn nameLabel ++ p2pButtons ++
           [ BeginChild ("##im_msgs_" <> convKeyText key) 0 (negate (max (46 * scale) (ihIM + 12))) False ]  -- #1b
        ++ msgLines
        ++ typingLine
        ++ [UIText " "]  -- bottom padding (yeuph 2026-09-13: descenders were clipped)
        ++ scrollCmd
        ++ [ ScrollFollowBottom ]
        ++ [ EndChild
           , Separator
           , chatBoxLine boxes key 4  -- #1b auto-grow (up to 4 rows)
           , SameLine
           , Button closeId "X"
           , EndWindow
           ]

renderIMMsg :: IMMessage -> [UICmd]
renderIMMsg im =
  let timePrefix = "[" <> imTime im <> "] "
      (nr, ng, nb) = if imIsMe im then (0.6, 0.8, 1.0) else (1.0, 0.8, 0.4)
  in [ ColorText timePrefix 0.4 0.4 0.4
     , SameLine
     , ColorText (imFrom im <> ": ") nr ng nb
     ] ++ renderTextWithURLs (replaceEmoji (imText im))

-- | Render text with clickable URL buttons.
-- Splits text on URL boundaries and renders URLs as cyan clickable buttons.
-- 'numberLinks' gives the buttons their numbers.
-- | Replace @secondlife:///app/agent/<uuid>/<verb>@ with the agent's NAME.
--
-- That URI form is how Second Life encodes a clickable avatar name — it is not a
-- link the user ever wants to read. Relay objects (parcel-chat repeaters, group
-- bridges) emit lines shaped @"<agent-uri>: message"@, i.e. "NAME: message". We were
-- rendering the raw 60-character URI as a full-width blue button, which (a) looked
-- nothing like a name, (b) pushed the actual sentence off the right edge, and
-- (c) gave every occurrence of the SAME agent an identical button label — hence
-- identical ImGui IDs, hence the "2 visible items with conflicting ID" overlay and
-- the hover-highlights-them-all-at-once behaviour yeuph screenshotted (2026-08-02).
--
-- Resolving to text kills all three at once: a name is short, it is not a widget, and
-- it carries no ID. Unresolved UUIDs fall back to a short prefix rather than the full
-- URI so an uncached name still cannot run off the edge.
resolveAgentLinks :: Map.Map String String -> Text -> Text
resolveAgentLinks nameCache = go
  where
    marker = "secondlife:///app/agent/"
    go t =
      let (before, rest) = T.breakOn marker t
      in if T.null rest
           then t
           else
             let afterMarker      = T.drop (T.length marker) rest
                 (uuidPart, tl)   = T.breakOn "/" afterMarker
                 -- tl is "/<verb>…"; drop the leading '/' and the verb token.
                 remainder        = if T.null tl
                                      then T.empty
                                      else T.dropWhile isVerbChar (T.drop 1 tl)
                 shown            = case Map.lookup (T.unpack uuidPart) nameCache of
                                      Just n  -> T.pack n
                                      Nothing -> T.take 8 uuidPart <> "..."
             in before <> shown <> go remainder
    isVerbChar c = c `notElem` (" :,\n\t" :: String)

-- | Lift a relay object's embedded speaker into the sender slot.
--
-- Applied ONLY when the sender name contains no alphanumeric character at all —
-- i.e. a punctuation-named relay object such as @.@ — so genuine avatar and object
-- names never take this path. Returns @(sender, body)@ unchanged when there is no
-- usable @"Name: "@ prefix to lift.
liftRelaySpeaker :: Text -> Text -> (Text, Text)
liftRelaySpeaker sender body
  | T.any isAlphaNum sender = (sender, body)
  | otherwise =
      let (nm, rest) = T.breakOn ": " body
      in if not (T.null rest) && T.any isAlphaNum nm && T.length nm <= 63
           -- normalize here too: relay objects write the FULL legacy name, so a
           -- lifted speaker must be stripped the same way chat senders are or the
           -- name-click lookup misses again for " Resident" avatars.
           then (T.pack (normalizeAvatarName (T.unpack nm)), T.drop 2 rest)
           else (sender, body)

renderTextWithURLs :: Text -> [UICmd]
renderTextWithURLs = renderTextWithURLsFrom True

-- | As 'renderTextWithURLs', but @startSameLine=False@ begins the text on a NEW
-- line at the panel's left margin instead of continuing after the preceding item.
--
-- This is what makes wrapped chat readable. ImGui aligns every wrapped
-- continuation line to the x where the TEXT ITEM STARTED -- so with the message
-- sharing a line with the name button, line 2 hung indented under the button
-- rather than returning to the left edge (yeuph 2026-08-02: "the second and all
-- after should move to the far left of the box ... like a typewriter"). There is
-- no wrap setting that fixes that; the text has to begin at the left margin, so
-- the message now sits UNDER its name button rather than beside it.
renderTextWithURLsFrom :: Bool -> Text -> [UICmd]
renderTextWithURLsFrom startSameLine txt =
  let segments = splitOnURLs txt
      cmds = case segments of
        []  -> [UIText ""]
        -- The no-URL fast path is the COMMON case for chat, so it must chunk too --
        -- it previously emitted one unbounded UIText and was where most tail-loss
        -- actually happened. Delegate rather than duplicating the logic.
        [s] | not (isURL s) -> renderSegment s
        _   -> concatMap renderSegment segments
  in if startSameLine then cmds else dropLeadingSameLine cmds
  where
    dropLeadingSameLine (SameLine : rest) = rest
    dropLeadingSameLine other             = other
    renderSegment s
      | isURL s   = [ SameLine
                    , ColorButton (fromIntegral W.urlBase) s 0.1 0.3 0.5   -- 'numberLinks' gives it number and name
                    , Tooltip ("Click to open: " <> s)
                    ]
      | T.null s  = []
      -- WRAP + TRUNCATION, and they are ONE fix (2026-08-02). A single UIText
      -- carrying a long line did both wrong at once: the engine renders text with
      -- ImGui::TextUnformatted (no wrapping anywhere in renderer_c_api), so it ran
      -- off the right edge; and UICmdRaw's char[128] silently ate everything past
      -- 127 BYTES. Wrapping alone would have produced neatly-wrapped messages that
      -- still lost their tail — a fix that looks broken. Splitting on the byte
      -- budget fixes both: each chunk survives the FFI whole, and dropping SameLine
      -- between chunks is what puts them on successive lines.
      -- UITextHang, not UIText: line 1 stays beside the name button and wrapped
      -- lines restart at the panel's left margin (yeuph 2026-08-02 -- "the first
      -- line still needs to start to the right of the button ... the second should
      -- move to the far left"). 2026-12-04: the body is ONE item. The 127-BYTE FFI
      -- budget is now handled by the marshaller (cmdsToRaws: head + UI_TEXT_CONT
      -- slices the engine joins), so the old per-127-B chunks -- and the forced line
      -- break each one put on screen -- are gone; only the pixel wrap breaks lines.
      | otherwise = [SameLine, UITextHang s]
    isURL s = T.isPrefixOf "http://" s || T.isPrefixOf "https://" s
           || T.isPrefixOf "secondlife://" s

-- | Give the link buttons of a window their numbers and names. A link has one number for the session and no two links
-- share one, so the click opens the link that was drawn. A second copy of a link in the list gets a name of its own:
-- ImGui takes two buttons with one name for one button, and only the first would answer. PIN_RENDER.
numberLinks :: GUIState -> [UICmd] -> IO [UICmd]
numberLinks gs cmds
  | any isLink cmds = go Map.empty cmds
  | otherwise       = pure cmds
  where
    isLink (ColorButton bid _ _ _ _) = bid == fromIntegral W.urlBase
    isLink _                         = False
    go :: Map.Map Int Int -> [UICmd] -> IO [UICmd]
    go copies (ColorButton bid url r g b : rest) | bid == fromIntegral W.urlBase = do
      n <- linkNumber gs url
      let copy = Map.findWithDefault 0 n copies
          -- DISPLAY-ONLY truncation: a link of 60 characters, drawn in full, pushed the rest of the message off the
          -- right edge (yeuph's screenshot, 2026-08-02). The tooltip shows more of it, up to the engine's 127 bytes.
          shown = if T.length url > 44 then T.take 41 url <> "..." else url
          name = shown <> "##u" <> T.pack (show n) <> "_" <> T.pack (show copy)
      (ColorButton (fromIntegral (W.urlBase + n)) name r g b :) <$> go (Map.insert n (copy + 1) copies) rest
    go copies (cmd : rest) = (cmd :) <$> go copies rest
    go _ []                = pure []

-- | The number of a link: the one it has, or the next. At 50,000 links the table starts over, so that no stream of links
-- fills the memory; the numbers run on, so one from before opens nothing, never another link.
linkNumber :: GUIState -> Text -> IO Int
linkNumber gs url = do
  LinkNumbers lastNo known <- readIORef (gsLinkNumbers gs)
  case Map.lookup url known of
    Just n  -> pure n
    Nothing -> do
      let n = lastNo + 1
          kept = if Map.size known >= 50000 then Map.empty else known
      writeIORef (gsLinkNumbers gs) $! LinkNumbers n (Map.insert (T.copy url) n kept)
      pure n

-- | The link that was drawn under this button number.
linkAt :: GUIState -> Word32 -> IO (Maybe Text)
linkAt gs bid = do
  LinkNumbers _ known <- readIORef (gsLinkNumbers gs)
  pure (listToMaybe [ url | (url, n) <- Map.toList known, W.urlBase + n == fromIntegral bid ])

-- | ShellExecuteExW "open" on a URL, after AllowSetForegroundWindow (cbits/bg_installer.c).
-- 0 = handed to the default browser, 1 = not opened (+ GetLastError, hInstApp), 7 = not Windows.
foreign import ccall safe "bg_open_url"
  c_openUrl :: CWString -> Ptr Word32 -> Ptr Word32 -> IO CInt

-- | Open a URL in the person's default browser. @Left why@ = it did not open; callers
-- say so (a log line, a chat line) instead of claiming it did.
--
-- M14: chat-sourced URLs are untrusted. The old `cmd /c start "" url` let cmd
-- interpret shell metacharacters in the URL (&, |, %, ^, ...) => command injection.
-- So (1) 'isSafeLaunchUrl' validates scheme + rejects any non-printable / space /
-- quote char (a refused URL is a Left, not a silent no-op), and (2) there is NO shell:
-- the URL goes to ShellExecuteExW as it is, so URL-legal-but-cmd-special chars
-- (& and %) are harmless.
-- 2026-12-20: the launch was rundll32 FileProtocolHandler through the process library,
-- with every failure caught and dropped. In a real click test on a fleet box it started
-- no browser at all while the caller logged "opened". ShellExecuteExW starts no child
-- process of ours (no handle inheritance, no C runtime descriptors) and reports failure.
openURLInBrowser :: String -> IO (Either String ())
openURLInBrowser url
  | not (isSafeLaunchUrl url) = pure (Left "refused: not a safe http(s)/secondlife link")
  | otherwise = do
      r <- try $ withCWString url $ \u -> alloca $ \errP -> alloca $ \instP -> do
             rc <- c_openUrl u errP instP
             err <- peek errP
             inst <- peek instP
             pure (rc, err, inst)
      pure $ case r of
        -- Its type, not its text: this goes into the run log, which never holds the link ([SEC-5]).
        Left (SomeException e) -> Left ("launch threw " ++ show (typeOf e))
        Right (0, _, _) -> Right ()
        Right (7, _, _) -> Left "opening links is not supported on this system"
        Right (rc, err, inst) -> Left ("Windows error " ++ show err ++ winErrName err
                                       ++ ", code " ++ show rc ++ ", hInstApp " ++ show inst)
  where
    winErrName :: Word32 -> String
    winErrName 2    = " (file not found)"
    winErrName 5    = " (access denied)"
    winErrName 1155 = " (no program is set to open this kind of link)"
    winErrName 1223 = " (cancelled)"
    winErrName _    = ""

-- | Accept only http(s)/secondlife URLs built from printable, non-space,
-- non-quote ASCII (URL-illegal bytes must be percent-encoded upstream). This
-- rejects the injection vectors that are not valid URL characters; the non-cmd
-- launch in 'openURLInBrowser' neutralises the ones that are (& and %).
isSafeLaunchUrl :: String -> Bool
isSafeLaunchUrl url =
     not (null url) && length url <= 2048
  && any (`isPrefixOf` url) ["http://", "https://", "secondlife://"]
  && all (\c -> c >= '!' && c <= '~' && c /= '"') url

-- | Split text into alternating plain/URL segments.
splitOnURLs :: Text -> [Text]
splitOnURLs txt
  | T.null txt = []
  | otherwise = case findNextURL txt of
      Nothing -> [txt]
      Just (before, url, after) ->
        (if T.null before then [] else [before])
        ++ [url]
        ++ splitOnURLs after

-- | Find the next URL in text, returning (before, url, after).
-- [LINK-SEARCH] Every drawing does this for every line on the screen, so it goes through the line once for each
-- beginning; it used to measure the rest of the line again at every letter.
findNextURL :: Text -> Maybe (Text, Text, Text)
findNextURL txt =
  case [ T.length before | beginning <- ["https://", "http://", "secondlife://"]
                         , let (before, rest) = T.breakOn beginning txt, not (T.null rest) ] of
    []    -> Nothing
    found -> let (before, rest) = T.splitAt (minimum found) txt
                 (url, after)   = T.splitAt (findURLEnd rest) rest
             in Just (before, url, after)

-- | [LINK-END] Where the link at the start of this text ends: at white space, a double quote or an angle bracket. What
-- closes the sentence around it is not part of it: "see https://a.b/c." and "(https://a.b/c)" opened a page that does
-- not exist. A closing bracket stays when the link itself opens one: "https://a.b/wiki/Foo_(bar)".
findURLEnd :: Text -> Int
findURLEnd t = go link (surplus '(' ')') (surplus '[' ']') (surplus '{' '}')
  where
    link = T.takeWhile (\c -> not (isSpace c || c == '"' || c == '<' || c == '>')) t
    surplus open close = T.count (T.singleton close) link - T.count (T.singleton open) link
    go :: Text -> Int -> Int -> Int -> Int
    go u paren square curly = case T.unsnoc u of
      Just (rest, c)
        | closesSentence c       -> go rest paren square curly
        | c == ')' && paren > 0  -> go rest (paren - 1) square curly
        | c == ']' && square > 0 -> go rest paren (square - 1) curly
        | c == '}' && curly > 0  -> go rest paren square (curly - 1)
      _ -> T.length u
    -- Outside ASCII everything but a letter, a digit or an accent: the French quote, the ellipsis, an emoji.
    closesSentence c = T.any (== c) ".,;:!?'*" || (c > '~' && not (isAlphaNum c || isMark c))

-- | [SCRIPT-BOX] A window that a script opens (Nothing = it is closed): the width follows the UI scale, the height is the
-- content's. The size is asked for in the first three frames of a box, and again when its content, the UI scale or the
-- viewer's window changes:
-- a size kept from the first box cut the third column of a later one off, or its last row. Not in every frame: the engine
-- cuts a window to the room between the bars one frame after the content has set its height (ui_components.h,
-- floaterBeforeBegin), so a box higher than that room changed its height in every frame until it was answered.
scriptWindow :: GUIState -> Text -> Float -> Float -> Float -> Maybe [UICmd] -> IO [UICmd]
scriptWindow gs panel x y w content = do
  scale <- readIORef (gsUiScale gs)
  win <- readIORef (gsWindowSize gs)
  boxes <- readIORef (gsScriptBoxNew gs)
  case content of
    Nothing -> do
      when (Map.member panel boxes) $ writeIORef (gsScriptBoxNew gs) $! Map.delete panel boxes
      pure []
    Just body -> do
      let asked = case Map.lookup panel boxes of
            Just (s, v, b, n) | s == scale && v == win && b == body -> n
            _ -> 0
          new = asked < 3
      when new $ writeIORef (gsScriptBoxNew gs) $! Map.insert panel (scale, win, body, asked + 1) boxes
      pure $ SetWindowPos x y : [ SetWindowSizeAlways (w * scale) 0 | new ]
          ++ PanelSpec.panelWindowCommand panel : body ++ [ EndWindow ]

-- | Script dialog popup: shows object message with clickable buttons.
renderScriptDialog :: GUIState -> IO [UICmd]
renderScriptDialog gs = do
  maybeDlg <- readIORef (gsScriptDialog gs)
  -- llTextBox (lane-DEVTOOLS 12-05): the engine keeps the input line's text per widget id, so each new text box
  -- (object, channel, message) starts empty; any other dialog, or none, forgets the last one.
  let tbKey = case maybeDlg of
        Just sd | ScriptPrompts.isTextBoxDialog (sdButtons sd) -> Just (sdObjectID sd, sdChannel sd, sdMessage sd)
        _ -> Nothing
  shown <- readIORef (gsTextBoxShownFor gs)
  when (shown /= tbKey) $ do
    case tbKey of
      Just _  -> setInputBuf (fromIntegral W.scriptTextBoxInput) ""
      Nothing -> pure ()
    writeIORef (gsTextBoxShownFor gs) tbKey
  scriptWindow gs "ScriptDialog" 400 200 420 $ case maybeDlg of   -- 420: three names of 12 letters side by side
    Nothing -> Nothing
    -- llTextBox: a line to type, [Submit] (EventHandlers: reply index 0, the typed text as the label) and [Ignore];
    -- never a "!!llTextBox!!" button. PIN_RENDER (per-frame ImGui on hs-render).
    Just sd | ScriptPrompts.isTextBoxDialog (sdButtons sd) ->
      Just (ScriptPrompts.textBoxBody (sdObjectName sd) (sdMessage sd))
    Just sd ->
      let msg = sdMessage sd
          objName = sdObjectName sd
          btns = zip [0 :: Word32 ..] (sdButtons sd)
          -- SL dialog layout: 3-column grid, first button at bottom-left
          chunked = chunksOf3 btns
          displayRows = reverse chunked
          btnCmds = concatMap renderBtnRow displayRows
          ignoreBtnId = fromIntegral W.scriptDialogIgnore :: Word32  -- B1: 7199 -> 34099 (off menu-bar 7100-7140 ImGui-id overlap)
      in Just $ [ ColorText objName 0.4 0.8 1.0
                , Separator
                , UIText msg
                , Separator
                ]
             ++ btnCmds
             ++ [ Separator
                , Button ignoreBtnId "Ignore" ]
  where
    -- [TWIN-NAMES] A script chooses its own words: two "-", or an "Ignore" that would take the click of ours.
    named i l = l <> "##" <> T.pack (show i)
    renderBtnRow :: [(Word32, Text)] -> [UICmd]
    renderBtnRow [] = []
    renderBtnRow ((i, l):rest) =
      -- B1: script-dialog reply buttons 7100+idx -> WidgetIds private band 34000+idx
      -- (was overlapping menu-bar items 7100-7140 → ImGui active-id cross-talk).
      ButtonWrap (fromIntegral (W.scriptDialogBtn (fromIntegral i))) (named i l)
        : concatMap (\(j, m) -> [SameLine, ButtonWrap (fromIntegral (W.scriptDialogBtn (fromIntegral j))) (named j m)]) rest
    chunksOf3 :: [a] -> [[a]]
    chunksOf3 [] = []
    chunksOf3 xs = let (h, t) = splitAt 3 xs in h : chunksOf3 t

-- | llLoadURL prompt (lane-DEVTOOLS 12-05): the object, its owner (the name cache; a group's name when the object is
-- group-owned; the UUID until the name reply lands), the script's message and the URL. [Open] (http/https only) and
-- [Ignore] are handled in 'processUIEvents'; nothing opens on receive. PIN_RENDER (per-frame ImGui on hs-render).
renderLoadURLPrompt :: GUIState -> IO [UICmd]
renderLoadURLPrompt gs = do
  mp <- readIORef (gsLoadURLPrompt gs)
  case mp of
    Nothing -> scriptWindow gs "LoadURL" 420 240 340 Nothing
    Just m -> do
      resolve <- guiPartyResolver gs
      let owner = ScriptPrompts.luOwnerID m
          kind = if ScriptPrompts.luOwnerIsGroup m then NL.GroupName else NL.AgentName
          ownerLabel = T.pack (fromMaybe (uuidToString owner) (resolve kind owner))
      scriptWindow gs "LoadURL" 420 240 340 (Just (ScriptPrompts.loadUrlBody ownerLabel m))

-- | llMapDestination prompt (lane-VIDEO 12-13): the object and the place it suggests. [Teleport] (handled in
-- EventHandlers) and [Ignore] / X (handled in 'processUIEvents'); nothing moves on receive. PIN_RENDER (per-frame
-- ImGui on hs-render); it reads the offer the UDP thread already forced.
renderScriptTpPrompt :: GUIState -> IO [UICmd]
renderScriptTpPrompt gs = do
  mp <- readIORef (gsScriptTpPrompt gs)
  scriptWindow gs "ScriptTeleport" 420 260 320 (ScriptPrompts.scriptTpBody <$> mp)

-- | Pay dialog: modal popup for paying an avatar or object.
-- Button IDs: 17000-17099 for pay dialog controls.
-- 17000=Pay button, 17001=Cancel, 17002=yes to the question, 17010+slot=quick-pay amounts (pdButtons), 17050=amount input
-- Cancel is the first row, always: an object's amounts arrive while the window is open and must not take its place.
-- A quick amount above PayPrice.payAskAbove asks once; the question stands instead of the amounts.
-- A person gets the standard buttons; an object gets ITS buttons and default amount from its PayPriceReply.
-- r2 (Envy READ 11-13): an object shows NO box and NO Pay until its first reply (P3; no reply after one re-request =
-- "didn't send its pay amounts"); the reply's default fills the box only while the box is blank (P1); the Pay button
-- says the exact amount it sends and is drawn only when the box holds a valid amount (P2, P6).
renderPayDialog :: GUIState -> IO [UICmd]
renderPayDialog gs = do
  maybePay <- readIORef (gsPayDialog gs)
  now <- getMonotonicTime
  case maybePay of
    Nothing -> [] <$ guiPayDrawn gs now payButtonIds []
    Just pd0 -> do
      -- PIN_RENDER: the engine's box is written on the render thread only. pdPrefill (open, /pay) is forced in;
      -- pdReplyFill (the object's default, left by the UDP thread) goes in only if the box is still blank.
      let sameTarget p = pdTargetUUID p == pdTargetUUID pd0
      pd1 <- case pdPrefill pd0 of
        Nothing -> pure pd0
        Just t  -> do
          setInputBuf 17050 (T.unpack t)
          atomicModifyIORef' (gsPayDialog gs) $ \m -> case m of
            Just p | sameTarget p && pdPrefill p == Just t -> (Just p { pdPrefill = Nothing }, ())
            other -> (other, ())
          pure pd0 { pdPrefill = Nothing }
      pd <- case pdReplyFill pd1 of
        Nothing -> pure pd1
        Just t  -> do
          before <- getInputBuf 17050
          when (PayPrice.replyMayFill before) $ setInputBuf 17050 (T.unpack t)
          atomicModifyIORef' (gsPayDialog gs) $ \m -> case m of
            Just p | sameTarget p && pdReplyFill p == Just t -> (Just p { pdReplyFill = Nothing }, ())
            other -> (other, ())
          pure pd1 { pdReplyFill = Nothing }
      live <- getInputBuf 17050
      let canPay = pdShowAmount pd && not (pdAwaitingPrice pd) && not (pdNoReply pd)
          shown = if canPay then PayPrice.payAmountToSend live else Nothing
      -- P6: what the Pay button shows this frame is the only amount a Pay click may send
      when (shown /= pdShownPay pd) $
        atomicModifyIORef' (gsPayDialog gs) $ \m -> case m of
          Just p | sameTarget p -> (Just p { pdShownPay = shown }, ())
          other -> (other, ())
      let quicks = zip [17010 ..] (take 5 (pdButtons pd)) :: [(Word32, Int)]
      counts <- guiPayDrawn gs now payButtonIds $ map (fmap (payWhat pd)) $ case pdAsk pd of
        Just amt -> [(17002, amt)]
        Nothing  -> quicks ++ [ (17000, amt) | Just amt <- [shown] ]
      let name = pdTargetName pd
          targetLabel = if pdIsAvatar pd then "Pay " else "Pay Object: "
          -- Rehearsal L2 (BoxName, 11-13): SameLine only BETWEEN the quick buttons (a trailing one put the next
          -- Separator on this row), and ButtonWrap so a row wider than the pinned 300 px window (a person's
          -- L$1/10/50/100/500) wraps onto a second line instead of running past the right edge.
          quickBtns = drop 1 (concat [ [SameLine, if counts i then ButtonWrap i lbl else ButtonWaiting i lbl True]
                                     | (i, amt) <- quicks, let lbl = "L$" <> T.pack (show amt) ])
          quickSection
            | pdAwaitingPrice pd = [ ColorText "Getting prices..." 0.6 0.6 0.6 ]
            | pdNoReply pd       = [ ColorText "This object didn't send its pay amounts. Try again." 0.9 0.7 0.4 ]
            | null quickBtns     = []
            | otherwise          = ColorText "Quick Pay:" 0.6 0.6 0.6 : quickBtns
          -- "###" keeps one ImGui id for the button while its label follows the amount.
          -- Rehearsal L2 (BoxName, 11-13): its OWN row under the box. As `SameLine` after the box it started past the
          -- right edge (the box takes the auto-resize default width, ~288 px, in the 300 px window), so a typed
          -- amount had no visible Pay button.
          payButton = case shown of
            Just amt -> [ costButton counts 17000 (PayPrice.payButtonLabel amt <> "###pay17000") ]
            Nothing  -> []
          payHint = case shown of
            Just _  -> []
            Nothing -> [ ColorText "Type an amount (L$1 or more)" 0.6 0.6 0.6 ]
          amountSection
            | canPay    = [ Separator
                          , ColorText "Custom Amount:" 0.6 0.6 0.6
                          , InputText 17050 "" ] ++ payButton ++ payHint
            | otherwise = []
          nothingToPay
            | canPay || pdAwaitingPrice pd || pdNoReply pd || not (null quickBtns) = []
            | otherwise = [ ColorText "This object offers no pay amounts." 0.6 0.6 0.6 ]
      -- Envy 11-13: "Cancel must always be reachable on a money dialog." SetWindowSize is FirstUseEver, so
      -- a height saved in the layout file won and cut Cancel off. The window fits its content every frame
      -- (the context menus' command), clamped to the viewport; the width stays pinned at 300.
      (winW, winH) <- readIORef (gsWindowSize gs)
      return $ [ FitWindowToContentAt 400 250 winW winH
               , SetWindowSizeAlways 300 0   -- after a fit: pins the width; the height fits the content
               , PanelSpec.panelWindowCommand "PayDialog"
               , ColorText (targetLabel <> name) 0.4 0.8 1.0
               , Button 17001 "Cancel"
               , Separator
               ] ++ (case pdAsk pd of
                      Just amt -> [ UIText ("Pay L$" <> T.pack (show amt) <> " to " <> name <> "?")
                                  , costButton counts 17002 ("Yes, pay L$" <> T.pack (show amt) <> "###payyes") ]
                      Nothing -> quickSection ++ nothingToPay ++ amountSection) ++
               [ EndWindow ]

-- | Notification modal: centered dialog for TP offers, friendship requests, group invites,
-- object offers.
-- Button IDs: 11900=Accept, 11901=Decline, 11903=Show Profile, 11904=History (link)
renderNotificationModal :: GUIState -> IO [UICmd]
renderNotificationModal gs = do
  activeId <- readIORef (gsActiveModal gs)
  case activeId of
    Nothing -> return []
    Just nid -> do
      pending <- readIORef (gsPendingNotifs gs)
      case filter (\n -> pnId n == nid) pending of
        [] -> do
          -- Stale modal ID — pop next
          guiPopNextModal gs
          return []
        (n:_) -> do
          now <- getCurrentTime
          let age = diffUTCTime now (pnReceivedAt n)
              ageStr = if age < 60
                       then T.pack (show (round age :: Int)) <> "s ago"
                       else T.pack (show (round (age / 60) :: Int)) <> "m ago"
              queueLen = length pending
              moreTxt = if queueLen > 1
                        then [ColorText ("(" <> T.pack (show (queueLen - 1)) <> " more pending)") 0.5 0.5 0.5]
                        else []
              (titleTxt, accentR, accentG, accentB, acceptLabel) = case pnType n of
                PendingTPOffer     -> ("Teleport Offer",       0.2, 0.8, 1.0, "Teleport")
                PendingTPRequest   -> ("Teleport Request",     0.2, 0.8, 1.0, "Offer Teleport")
                PendingFriend      -> ("Friendship Request",   0.2, 0.9, 0.3, "Accept")
                PendingGroupInvite -> ("Group Invitation",     0.7, 0.3, 0.9, "Accept")
                PendingObjectOffer -> (T.pack IMD.objectOfferTitle, 1.0, 0.65, 0.2, "Accept")
              isObjectOffer = pnType n == PendingObjectOffer
              -- An object's offer: pnMessage is the offer's message (a store object's quoted name +
              -- SLURL shows as the name, and its region as "at <region>", in grey); say what Decline
              -- does to it.
              offerMsg = T.unpack (pnMessage n)
              bodyCmds
                | isObjectOffer = [ UIText (T.pack (IMD.objectOfferText offerMsg)) ]
                                  ++ [ ColorText (T.pack place) 0.6 0.6 0.6 | Just place <- [IMD.objectOfferPlace offerMsg] ]
                                  ++ [ ColorText (T.pack IMD.objectOfferDeclineNote) 0.6 0.6 0.6 ]
                | otherwise     = [ UIText (pnMessage n) ]
              -- The window's title already names an object's offer; the coloured label repeats it.
              labelCmds
                | isObjectOffer = []
                | otherwise     = [ ColorText titleTxt accentR accentG accentB, Separator ]
              -- Left out for an object's offer: the button opens an avatar profile, the offer comes
              -- from an object, and the docs do not say whose ID its sender field holds.
              profileCmds
                | isObjectOffer = []
                | otherwise     = [ SameLine, Button 11903 "Profile", Tooltip "View sender's profile" ]
          return $
            [ CenterWindowOnAppearance
            , SetWindowSize 350 0
            , PanelSpec.panelWindowWithTitle "NotificationModal" (titleTxt <> "##hs_notif_modal")
            ] ++ labelCmds ++
            [ ColorText (pnSenderName n) 0.9 0.8 0.3
            ] ++ bodyCmds ++
            [ Separator
            , ColorText ("Received " <> ageStr) 0.4 0.4 0.4
            , Separator
            , ColorButton 11900 acceptLabel accentR accentG accentB
            , SameLine
            , ColorButton 11901 "Decline" 0.7 0.2 0.2
            ] ++ profileCmds ++ moreTxt ++
            -- The history's door while something is pending (the Alerts button opens only this modal);
            -- it closes this modal, and Alerts brings the item back.
            [ TextButton 11904 "History" 0.45 0.7 1.0
            , EndWindow
            ]

-- | [INVPRE] renderInventory's whole-tree derivations: the per-parent view with raw record UUIDs
-- deduped render-wide (the same item/folder can end up under more than one parent key after a merge;
-- the action-table builder still sees and logs the duplicate registration, while the view emits only
-- its first row, smallest parent key wins), the inventory index, and the item count.
-- [INV46] The index comes in from the shared memo ('inventoryIndexOf' on the same map).
{-# INLINE deriveInventoryView #-}
deriveInventoryView :: InventoryIndex -> Map.Map String [InvEntry] -> (Map.Map String [InvEntry], InventoryIndex, Int)
deriveInventoryView index nodesRaw = (nodes, index, sum [length c | c <- Map.elems nodes])
  where
    recordHome = Map.fromListWith (\_ old -> old)
                   [ (entryRecordId entry, fk)
                   | (fk, entries) <- Map.toAscList nodesRaw
                   , entry <- entries ]
    entryRecordId InvEntryItem{ieItemId = iid} = iid
    entryRecordId InvEntryFolder{ieFolderId = fid} = fid
    nodes = Map.mapWithKey
              (\fk -> filter (\e -> case e of
                                      InvEntryItem{ieItemId = iid} -> Map.lookup iid recordHome == Just fk
                                      InvEntryFolder{ieFolderId = fid} -> Map.lookup fid recordHome == Just fk))
              nodesRaw

-- | Inventory panel: tree view of folders and items.
renderInventory :: GUIState -> InventoryState -> Float -> Float -> IO [UICmd]
renderInventory gs inv winW winH = do
  rootId <- readIORef (invRootFolderId inv)
  nodesRaw <- readIORef (invNodes inv)
  openFolders <- readIORef (invOpenFolders inv)
  loading <- readIORef (invLoading inv)
  searchText <- readIORef (invSearchText inv)
  selectedItem <- readIORef (invSelectedItem inv)
  -- Sync with gsInvContextMenu (cleared by Escape in WndProc)
  gsCtx <- readIORef (gsInvContextMenu gs)
  case gsCtx of
    Nothing -> writeIORef (invContextMenu inv) Nothing
    _ -> pure ()
  contextItem <- readIORef (invContextMenu inv)
  wornState <- readIORef (invWornState inv)
  actionFrame <- readIORef (invActionFrame inv)
  recentSeq <- readIORef (invRecentItems inv)
  multiSel <- readIORef (invEMultiSelected (gsInvEnhanced gs))
  sortMode <- readIORef (invSortMode inv)
  sortAsc <- readIORef (invSortAsc inv)
  typeFilter <- readIORef (invTypeFilter inv)
  renamingState <- readIORef (invRenaming inv)
  folderCtx <- readIORef (invFolderCtx inv)
  (ctxMx, ctxMy) <- readIORef (invCtxMenuPos inv)
  trashConfirm <- readIORef (invTrashConfirm inv)                 -- W4: Empty Trash asks first
  clipboard <- readIORef (invEClipboard (gsInvEnhanced gs))       -- W4: Cut / Paste here
  -- [INVPRE] The whole-tree derivations are rebuilt only when invNodes is a new map; with the whole
  -- inventory preloaded they were O(entire inventory) on every open-panel frame.
  -- [INV46] Default: the view / index / count of 'refreshInvDerived', updated per changed raw bucket
  -- (refreshInventoryActionFrame ran it earlier this frame, so this call hits). The rows / search /
  -- count memos below key on the VIEW object, so a publish that changes no bucket keeps them hitting.
  -- OPENGIRL_INV_INCR=0: the whole-map path, keyed on the raw map as before.
  (nodes, inventoryIndex, totalItems, memoKey) <- if invIncr inv
    then do
      (d, _) <- refreshInvDerived inv
      case d of
        InvDerived{ dView = v, dIndex = ix, dCount = c } -> pure (v, ix, c, v)
    else do
      viewMemo <- readIORef (invViewMemo inv)
      (n', ix', c') <- case viewMemo of
            Just (k, v) | samePtr k nodesRaw -> pure v
            _ -> do
              index <- inventoryIndexOf inv nodesRaw   -- [INV46] shared with Worn / Recent / handlers
              pure (deriveInventoryView index nodesRaw)
      case viewMemo of
        Just (k, _) | samePtr k nodesRaw -> pure ()
        _ -> writeIORef (invViewMemo inv) (Just (nodesRaw, (n', ix', c')))
      pure (n', ix', c', nodesRaw)
  let rootKey = uuidToString rootId
      -- Clamp the context-menu / rename origin so a right-click near the bottom
      -- or right edge does not push the panel off-screen (yeuph: the attach/detach
      -- menu dropped below the screen). Bump the top up so an estimated-height
      -- menu keeps its bottom on-screen.
      ctxMenuW = 210 :: Float
      ctxMenuH = 240 :: Float
      ctxX = max 4 (min ctxMx (winW - ctxMenuW))
      ctxY = max 4 (min ctxMy (winH - ctxMenuH))
      needle = T.toLower searchText
      searching = not (T.null needle)
      -- Item properties panel
      propsPanel = case selectedItem of
        Nothing -> []
        Just entry@(InvEntryItem {ieName = name, ieAssetType = at,
                                  ieDesc = desc,
                                  iePermOwner = po, iePermNext = pn}) ->
          let permStr mask = (if mask .&. 0x00002000 /= 0 then "M" else "-")
                          ++ (if mask .&. 0x00008000 /= 0 then "C" else "-")
                          ++ (if mask .&. 0x00040000 /= 0 then "T" else "-")
          in [ SetWindowSizeAlways 280 0
             , PanelSpec.panelWindowCommand "InventoryItemProperties"
             , ColorText (T.pack name) 0.5 0.9 1.0
             , UIText (T.pack ("Type: " ++ assetTypeName at))
             ] ++ uiTextFull (T.pack ("Desc: " ++ desc))  -- one UIText keeps only 127 bytes
             ++ [ Separator
             , UIText (T.pack ("Owner perms: " ++ permStr po))
             , UIText (T.pack ("Next perms:  " ++ permStr pn))
             , Separator
             , Button 13002 "Close"
             , EndWindow
             ]
        _ -> []
      -- Context menu
      ctxPanel = case contextItem of
        Nothing -> []
        Just entry@(InvEntryItem {ieAssetType = at}) ->
          let invT = ieInvType entry  -- inventory type (reliable for links)
              wearBtns
                | invT == 18 || invT == 5 || invT == 13 = [Button 13011 "Wear", SameLine, Button 13016 "Take Off"]
                | invT == 6  = [ Button 13012 "Wear", Tooltip "Replace what is on its attachment point"
                               , SameLine, Button 13033 "Add", Tooltip "Attach and keep what is already there"
                               , SameLine, Button 13017 "Detach" ]
                | otherwise = []
              -- A1 (lane-OUTFIT): Teleport / Play from the RESOLVED asset type (a link counts as its
              -- target). Gestures get no Activate: there is no gesture player yet (beta).
              playBtns = case itemPlayAction inventoryIndex entry of
                Just (PlayTeleport _)  -> [Button 13013 "Teleport", Tooltip "Teleport to this landmark"]
                Just (PlayAnimation _) -> [ Button 13013 "Play", Tooltip "Play this animation on your avatar (others see it)"
                                          , SameLine, Button 13038 "Stop" ]
                Just (PlaySound _)     -> [Button 13013 "Play", Tooltip "Play this sound (only you hear it)"]
                Nothing -> []
          -- Owner 09-27: the fixed 200-px window cut buttons off. Auto-fit to the content at the click
          -- point, clamped to the viewport (the same command the world right-click menu uses).
          in [ FitWindowToContentAt ctxX ctxY winW winH
             , PanelSpec.panelWindowCommand "InventoryItemContext"
             , ColorText (T.pack (ieName entry)) 0.5 0.9 1.0
             , Separator
             ] ++ wearBtns ++ playBtns ++
             [ Button 13010 "Properties"
             , Button 13032 "Give..."
             , Button 13026 "Rename"
             , Button 13034 "Cut", Tooltip "Then right-click a folder and choose Paste here"
             , Button 13015 "Delete"
             , Separator
             , Button 13019 "Close"
             , EndWindow
             ]
        Just (InvEntryFolder {ieType = ftype}) ->
          [ FitWindowToContentAt ctxX ctxY winW winH
          , PanelSpec.panelWindowCommand "InventoryFolderContext"
          ] ++ (if ftype == 47   -- an outfit: the Outfits panel's Wear / Add (lane-OUTFIT O3)
                  then [ Button 13014 "Wear outfit", Tooltip "Replace what you are wearing with this outfit"
                       , Button 13018 "Add to outfit", Tooltip "Put this outfit on and keep what you are wearing"
                       , Separator ]
                  else []) ++
          [ Button 13031 "New Folder" ]
          ++ (case clipboard of   -- W4 Move: the entry a Cut picked goes into this folder
                Just _ -> [Button 13035 "Paste here"]
                Nothing -> []) ++
          [ Separator
          , Button 13026 "Rename"
          , Button 13034 "Cut", Tooltip "Then right-click another folder and choose Paste here"
          , Button 13029 "Delete Folder"
          , Separator
          , Button 13030 "Close"
          , EndWindow
          ]
      renamePanel = case renamingState of
        Just (_uuid, rText, _isFolder) ->
          [ SetWindowPosAlways ctxX ctxY
          , SetWindowSizeAlways 260 0
          , PanelSpec.panelWindowCommand "InventoryRename"
          -- INV-7 / rename-no-op fix: the rename InputText MUST use a dedicated,
          -- non-colliding widget id. Id 3009 is ALSO the Console search box
          -- (Panels.hs:1027 + the TextChanged 3009 handler at :472), so the two
          -- widgets shared engine buffer slot (3009 % 16 == 1) and the same ImGui
          -- label hash whenever the Console was open — the rename buffer got
          -- clobbered and the typed name never reached the apply handler. But
          -- 13056 (% 16 == 0) ALSO collides — slot 0 is the always-on Chat search
          -- box (3008) and Quick Find (22000). Use 13058 (% 16 == 2), a free slot.
          , InputText 13058 rText
          , Button 13027 "OK"
          , SameLine
          , Button 13028 "Cancel"
          , EndWindow
          ]
        Nothing -> []
  -- [INVFILTER] The Browse rows are rebuilt only when one of their inputs changes. The GUI rebuilds
  -- every open panel every 5th frame on a timer (Frame/PanelSubmit.hs); before this, each of those
  -- rebuilds re-sorted every open folder and, under a search, re-walked each shown folder's whole
  -- subtree. Key = every input the rows read: the IORef-held structures by POINTER (each write swaps
  -- in a new object), the query / type filter / sort / root by value. The search keys (lower-cased
  -- names) ride with the memo and are rebuilt only for a new inventory map.
  -- PIN_RENDER: read, built, forced and written on hs-render only (renderAllPanels).
  -- The pointer keys are bound to VARIABLES by the record pattern before samePtr sees them:
  -- reallyUnsafePtrEquality# does not force its arguments, so samePtr (bmNodesRaw bm) x would
  -- compare a freshly allocated selector thunk and miss on every rebuild (cb50b892 --check, M1 FAIL).
  browseMemo <- readIORef (invBrowseMemo inv)
  -- [INV46] memoKey = the view object (default) or nodesRaw (OPENGIRL_INV_INCR=0); see BrowseMemo.
  let searchIndex = case browseMemo of
        Just BrowseMemo{ bmNodesRaw = bkNodes, bmIndexKey = bkIx, bmIndex = bkIndex }
          | samePtr bkNodes memoKey && samePtr bkIx inventoryIndex -> bkIndex
        _ -> buildSearchIndex inventoryIndex nodes
      browseHit = case browseMemo of
        Just BrowseMemo{ bmNodesRaw = bkNodes, bmOpen = bkOpen, bmLoading = bkLoading
                       , bmActions = bkActions, bmWorn = bkWorn, bmRootKey = bkRoot
                       , bmSearchText = bkQuery, bmTypeFilter = bkType, bmSortMode = bkSortMode
                       , bmSortAsc = bkSortAsc, bmRows = bkRows }
          | samePtr bkNodes memoKey && samePtr bkOpen openFolders && samePtr bkLoading loading
            && samePtr bkActions actionFrame && samePtr bkWorn wornState && bkRoot == rootKey
            && bkQuery == searchText && bkType == typeFilter && bkSortMode == sortMode
            && bkSortAsc == sortAsc -> Just bkRows
        _ -> Nothing
  rootNodes <- case browseHit of
    Just bkRows -> pure bkRows
    Nothing -> do
      let rows = inventoryBrowseRows searchIndex BrowseInputs
            { biNodes = nodes, biIndex = inventoryIndex, biRootKey = rootKey
            , biOpenFolders = openFolders, biLoading = loading, biActionFrame = actionFrame
            , biWornState = wornState, biSearchText = searchText, biTypeFilter = typeFilter
            , biSortMode = sortMode, biSortAsc = sortAsc }
      -- Force every row here, once per change (UICmd fields are strict: WHNF is the whole row).
      _ <- evaluate (foldl' (\n c -> c `seq` n + 1) (0 :: Int) rows)
      writeIORef (invBrowseMemo inv) (Just BrowseMemo
        { bmNodesRaw = memoKey, bmIndexKey = inventoryIndex, bmIndex = searchIndex, bmOpen = openFolders, bmLoading = loading
        , bmActions = actionFrame, bmWorn = wornState, bmRootKey = rootKey, bmSearchText = searchText
        , bmTypeFilter = typeFilter, bmSortMode = sortMode, bmSortAsc = sortAsc, bmRows = rows })
      pure rows
  -- [INVSEARCH] F3: while a search is on, the count reads "N of M items" (N = entries whose own name or
  -- description matches, under the type filter). Memoised on (invNodes map, needle, type filter), so
  -- it costs one walk per edit or folder load, never one per frame. PIN_RENDER (render thread only).
  shownItems <- if not searching then pure totalItems else do
    countMemo <- readIORef (invFilterCountMemo inv)
    case countMemo of
      Just (memoNodes, memoNeedle, memoType, memoCount)
        | samePtr memoNodes memoKey && memoNeedle == needle && memoType == typeFilter -> pure memoCount
      _ -> do
        -- [INVFILTER] the same lower-cased keys as the rows (entrySelfMatches); folders count by
        -- their own name only, and only with no type filter, as before.
        let selfMatches ix = case ixEntry ix of
              InvEntryFolder{} -> typeFilter < 0 && entrySelfMatches needle typeFilter ix
              _ -> entrySelfMatches needle typeFilter ix
            matchCount = length [ () | ixs <- Map.elems searchIndex, ix <- ixs, selfMatches ix ]
        matchCount `seq` writeIORef (invFilterCountMemo inv) (Just (memoKey, needle, typeFilter, matchCount))
        pure matchCount
  let sortDir = if sortAsc then "^" else "v"
      sortLabel = case sortMode of
        1 -> "Date " <> sortDir
        2 -> "Type " <> sortDir
        _ -> "Name " <> sortDir
      filterLabel = case typeFilter of
        5  -> "Clothing"
        6  -> "Objects"
        0  -> "Textures"
        10 -> "Scripts"
        3  -> "Landmarks"
        1  -> "Sounds"
        20 -> "Animations"
        13 -> "Bodyparts"
        _  -> "All"
  -- Inline worn items for the Worn tab
  let sortedWorn = projectWornRows inventoryIndex wornState
      wornCount = length sortedWorn
      wornCmds = if null sortedWorn
        then [ColorText "(nothing worn)" 0.4 0.4 0.4]
        else concatMap (\(idx, row) ->
          let detachId = 10600 + fromIntegral idx :: Word32
              icon = wornKindIcon (wrKind row)
          in [ UIText (T.pack $ icon ++ " " ++ wrName row)
             , SameLine, ButtonWrap detachId ("Detach##wr" <> T.pack (show idx))  -- S3 GUI review M2: Worn's twin
             ]
        ) (zip [0 :: Int ..] (take 99 sortedWorn))
  -- Inline recent items for the Recent tab
  let recentItems = toList recentSeq
      recentCmds = if null recentItems
        then [ColorText "(no recent items)" 0.4 0.4 0.4]
        else concatMap (\entry -> case entry of
          item@InvEntryItem{ieItemId = iid'} ->
            let projected = projectInventoryEntry inventoryIndex item
                icon = projectedInventoryIcon projected
                worn = if inventoryEntryWorn inventoryIndex wornState item then " (worn)" else ""
                label = T.pack (icon ++ " " ++ pirName projected ++ worn) <> "##ri" <> T.pack iid'
            in case inventoryActionId actionFrame (InventoryItemAction iid') of
                 Just itemBtnId -> [ButtonRow itemBtnId label]
                 Nothing -> [ColorText (T.pack (pirName projected ++ " [action unavailable]")) 0.8 0.3 0.3]
          _ -> []
        ) recentItems
  -- Multi-select batch toolbar
  let selCount = Set.size multiSel
      batchBar = if selCount > 0
        then [ Separator
             , ColorText (T.pack (show selCount ++ " selected")) 0.8 0.8 0.2
             , SameLine, Button 14321 "Wear"
             , SameLine, Button 14322 "Detach"
             , SameLine, Button 14320 "Delete"
             , SameLine, Button 14301 "Clear"
             ]
        else []
      wornTabLabel = "Worn(" <> T.pack (show wornCount) <> ")"
      recentTabLabel = "Recent(" <> T.pack (show (length recentItems)) <> ")"
  activeTab <- readIORef (invEActiveTab (gsInvEnhanced gs))
  -- Received tab: server-dated items under the inventory root, newest first (see receivedView).
  recvDays <- readIORef (invEReceivedDays (gsInvEnhanced gs))
  recvMine <- readIORef (invEReceivedMine (gsInvEnhanced gs))
  recvCmds <- if activeTab /= 4 then pure [] else do
    nowS <- (floor . utcTimeToPOSIXSeconds) <$> getCurrentTime :: IO Int
    ourAgent <- readIORef (gsOurAgentId gs)
    everRead <- readIORef (invEverRead inv)
    loadingNow <- readIORef (invLoading inv)
    silent <- (`Map.withoutKeys` everRead) <$> readIORef (invNoAnswer inv)
    memo <- readIORef (invEReceivedMemo (gsInvEnhanced gs))
    offers <- readIORef (gsInvOfferLog gs)
    -- Names of last owners: written by the UUIDNameReply wiring only (MessageWiring.wireNameReply), read here.
    names <- readIORef (gsNameCache gs)
    let hourB = nowS `div` 3600
    (rv, rowDates) <- case memo of
      -- Keyed on nodesRaw (the map read from the IORef, same object every frame until it changes),
      -- NOT on the derived `nodes`: that one is a fresh lazy binding each frame, so a pointer test
      -- against it would miss every frame and re-walk the whole inventory per frame.
      -- The two sets are keyed the same way (the object read from each IORef; every write swaps in a
      -- new one), not by size: one folder leaving invLoading as another enters keeps the size.
      Just (k, d, m, (er, ld), hb, v, ds) | samePtr k nodesRaw && d == recvDays && m == recvMine
                                            && samePtr er everRead && samePtr ld loadingNow && hb == hourB -> pure (v, ds)
      _ -> do
        tz <- getCurrentTimeZone
        let v = receivedView rootKey ourAgent nowS recvDays recvMine everRead loadingNow nodes
            -- Each drawn row's exact server date (created_at), for its tooltip: local time plus the UTC offset.
            -- The label stays neutral until a live gift test shows what created_at means for a GIVEN item.
            ds = [ "Server date: " <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M (UTC%z)"
                                                (utcToZonedTime tz (posixSecondsToUTCTime (fromIntegral (ieCreatedAt e)))))
                 | (e, _) <- rvRows v ]
        -- Force the whole derivation (and the tooltip strings) here, once per key change, not per frame.
        length (rvRows v) + rvTotal v + rvNoDate v + rvHiddenMine v + rvUnfetched v + sum (map T.length ds) `seq`
          writeIORef (invEReceivedMemo (gsInvEnhanced gs)) (Just (nodesRaw, recvDays, recvMine, (everRead, loadingNow), hourB, v, ds))
        pure (v, ds)
    -- This session's IM offer says "from" and stays first; otherwise the item's own last owner, never as "from".
    let fromOf e = case lookup (ieName e) offers of
          Just who | not (null who) -> "  from " ++ who
          _ -> maybe "" ("  " ++) (receivedLastOwnerLabel ourAgent (`Map.lookup` names) e)
        ageDays e = (nowS - ieCreatedAt e) `div` 86400
        dayLabel d | d <= 0 = "Today"
                   | d == 1 = "Yesterday"
                   | otherwise = T.pack (show d ++ " days ago")
        rowCmds _ [] = []
        rowCmds prev (((item@InvEntryItem{ieItemId = iid'}, crumb), tip) : more) =
          let d = ageDays item
              hdr = if prev == Just d then [] else [ColorText (dayLabel d) 0.4 0.8 0.6]
              projected = projectInventoryEntry inventoryIndex item
              icon = projectedInventoryIcon projected
              worn = if inventoryEntryWorn inventoryIndex wornState item then " (worn)" else ""
              label = T.pack (icon ++ " " ++ pirName projected ++ worn) <> "##rc" <> T.pack iid'
              btn = case inventoryActionId actionFrame (InventoryItemAction iid') of
                      Just itemBtnId -> [Button itemBtnId label]
                      Nothing -> [ColorText (T.pack (pirName projected ++ " [action unavailable]")) 0.8 0.3 0.3]
          in hdr ++ btn ++ [Tooltip tip, SameLine, ColorText (T.pack ("  " ++ (if null crumb then "(top)" else crumb) ++ fromOf item)) 0.4 0.4 0.4]
             ++ rowCmds (Just d) more
        rowCmds prev (_ : more) = rowCmds prev more
        status | rvUnfetched rv <= 0 = []
               -- [INV-ASIDE] all that is left gives no answer even when asked alone: say which, the rest is here
               | rvUnfetched rv <= Map.size silent =
                   [ ColorText (T.pack ("No answer from the server for: " ++ intercalate ", " (take 3 (Map.elems silent))
                       ++ (if Map.size silent > 3 then " ..." else ""))) 0.95 0.75 0.3
                   , ColorText "It is asked again later. All other folders are loaded." 0.95 0.75 0.3 ]
               | otherwise = [ ColorText (T.pack ("Still loading " ++ show (rvUnfetched rv)
                                 ++ " folders - this list may be incomplete")) 0.95 0.75 0.3 ]
        notes = [ ColorText (T.pack (show (rvNoDate rv) ++ " items have no date and are not listed")) 0.5 0.5 0.5
                | rvNoDate rv > 0 ]
             ++ [ ColorText (T.pack ("Showing first " ++ show receivedMaxRows ++ " of " ++ show (rvTotal rv))) 0.5 0.5 0.5
                | rvTotal rv > receivedMaxRows ]
        mineNote = if recvMine then "Mine: shown" else "Mine: hidden (" <> T.pack (show (rvHiddenMine rv)) <> ")"
    pure $ [ ButtonWrap 14307 ("Last " <> T.pack (show recvDays) <> " days")
           , Tooltip "Cycle window: 3 / 14 / 30 days"
           , SameLine
           , ButtonWrap 14308 mineNote
           , Tooltip "Items you created yourself are hidden unless you include them"
           , ColorText (T.pack (show (rvTotal rv) ++ " received")) 0.5 0.5 0.5
           ] ++ status ++ notes
             ++ [ BeginChild "##inv_received" 0 0 False ]
             ++ (if null (rvRows rv) && rvUnfetched rv == 0
                   then [ColorText "(nothing received in this window)" 0.4 0.4 0.4] else [])
             ++ rowCmds Nothing (zip (rvRows rv) rowDates) ++ [ EndChild ]
  -- [LIB] The Linden Library under the user's tree (lane-GUI Library v1, 12-18): its own rows and button
  -- band (W.libRow idx = position in the rows drawn, published to lsRows for the click), never in
  -- invNodes. Hidden while a search or type filter is on (the Library is not searched). PIN_RENDER:
  -- lsOpen / lsRows / lsCtx are render-thread refs; lsNodes / lsLoading / lsFetched hold only values
  -- their writers forced (Viewer.Library).
  let lib = invLib inv
  libRoot <- readIORef (Lib.lsRoot lib)
  libNodes <- readIORef (Lib.lsNodes lib)
  libOpen <- readIORef (Lib.lsOpen lib)
  libLoading <- readIORef (Lib.lsLoading lib)
  libFetched <- readIORef (Lib.lsFetched lib)
  libCtx <- readIORef (Lib.lsCtx lib)
  let libShown = not searching && typeFilter < 0
      libRowsAll = if libShown then Lib.libVisibleRows libRoot libNodes libOpen libLoading libFetched else []
      libIndexed = zip [0 :: Int ..] (take Lib.libRowCap libRowsAll)
      libRowEntry r = case r of
        Lib.LibRowFolder _ e _ _ -> Just e
        Lib.LibRowItem _ e -> Just e
        Lib.LibRowNote _ _ -> Nothing
      libRowMap = Map.fromList [ (i, e) | (i, r) <- libIndexed, Just e <- [libRowEntry r] ]
      libIndent depth = T.pack (replicate (depth * 2) ' ')
      libRowCmd (i, r) = case r of
        Lib.LibRowFolder depth e isOpen isLoading ->
          let name = if depth == 0 then "Library (read-only)" else folderTypeIcon (ieType e) ++ ieName e
              label = libIndent depth <> T.pack ((if isOpen then "v " else "> ") ++ name ++ (if isLoading then " ..." else ""))
                      <> "##lf" <> T.pack (ieFolderId e)
          in ButtonRow (fromIntegral (W.libRow i)) label
             : [ Tooltip "Linden Library: read-only. Copy items into your inventory." | depth == 0 ]
        Lib.LibRowItem depth e ->
          [ ButtonRow (fromIntegral (W.libRow i))
              (libIndent depth <> "  " <> T.pack (assetTypeIcon (ieAssetType e)) <> " " <> T.pack (ieName e)
               <> "##li" <> T.pack (ieItemId e)) ]
        Lib.LibRowNote depth note -> [ ColorText (libIndent depth <> "  " <> T.pack note) 0.5 0.5 0.5 ]
      libCmds = concatMap libRowCmd libIndexed
                ++ [ ColorText "  (more Library rows than can be shown; close a folder)" 0.5 0.5 0.5
                   | length libRowsAll > Lib.libRowCap ]
      -- The Library item menu: Copy to My Inventory (into the user's folder of the item's type, else the
      -- root), Copy (then Paste here on one of the user's folders), Properties (read-only), Close.
      libDestName e =
        let dest = Lib.libDestFolder rootKey nodesRaw e
        in case [ n | InvEntryFolder n f _ <- Map.findWithDefault [] rootKey nodesRaw, f == dest ] of
             (n : _) -> n
             [] -> "My Inventory"
      libCtxPanel = case libCtx of
        Just e@InvEntryItem{} ->
          [ FitWindowToContentAt ctxX ctxY winW winH
          , PanelSpec.panelWindowCommand "InventoryLibraryContext"
          , ColorText (T.pack (ieName e)) 0.5 0.9 1.0
          , ColorText "Library item (read-only)" 0.5 0.5 0.5
          , Separator
          ] ++ (if Lib.libCopyable e
                  then [ Button (fromIntegral W.libMenuCopyToInv) "Copy to My Inventory"
                       , Tooltip (T.pack ("Puts a copy in your " ++ libDestName e ++ " folder"))
                       , Button (fromIntegral W.libMenuCopy) "Copy (to paste)"
                       , Tooltip "Then right-click one of your folders and choose Paste here" ]
                  else [ ColorText "This item can't be copied" 0.8 0.5 0.4 ]) ++
          [ Button (fromIntegral W.libMenuProperties) "Properties"
          , Separator
          , Button (fromIntegral W.libMenuClose) "Close"
          , EndWindow
          ]
        _ -> []
  writeIORef (Lib.lsRows lib) $! libRowMap
  let viewContent = case activeTab of
        4 -> recvCmds
        1 -> -- Recent view
          [ BeginChild "##inv_recent" 0 0 False ] ++ recentCmds ++ [ EndChild ]
        2 -> -- Worn view
          [ BeginChild "##inv_worn" 0 0 False ] ++ wornCmds ++ [ EndChild ]
        _ -> -- Browse view (default)
          [ filterBoxCmd 3007
          , SameLine
          , ColorText (filterCountText searchText shownItems totalItems) 0.5 0.5 0.5
          -- S3 GUI review 3 (2026-11-05): ButtonWrap, so Sort / Asc / Show wrap instead of clipping at ~355 px.
          , SameLine
          , ButtonWrap 13023 ("Sort: " <> sortLabel)
          , SameLine
          , ButtonWrap 13025 (if sortAsc then "Asc" else "Desc")
          , SameLine
          , ButtonWrap 13024 ("Show: " <> filterLabel)
          , MainAction, Button 13020 "+ Folder"
          , SameLine
          , Button 13022 "Refresh"
          , SameLine
          ] ++ (case trashConfirm of
                  -- W4 (e): the only permanent delete asks first, in place of its button
                  Just n ->
                    [ ColorText (T.pack ("Permanently delete " ++ show n ++ (if n == 1 then " item" else " items")
                                         ++ " in Trash? This can't be undone.")) 0.95 0.55 0.45
                    , ColorButton 13036 "Empty" 0.8 0.2 0.2
                    , SameLine
                    , Button 13037 "Cancel"
                    ]
                  Nothing -> [ ColorButton 13021 "Empty Trash" 0.8 0.2 0.2 ]) ++
          [ BeginChild "##inv_tree" 0 0 False
          ] ++ rootNodes ++ libCmds ++ [ EndChild ]
  return $ [ PanelSpec.panelWindowCommand "Inventory"
           -- View switcher buttons (no ImGui tabs — avoids event noise)
           , ButtonStrip 4
           , ColorButton 14302 "Browse" (if activeTab == 0 then 0.2 else 0.4) (if activeTab == 0 then 0.7 else 0.4) (if activeTab == 0 then 0.2 else 0.4)
           , SameLine
           , ColorButton 14303 recentTabLabel (if activeTab == 1 then 0.2 else 0.4) (if activeTab == 1 then 0.7 else 0.4) (if activeTab == 1 then 0.2 else 0.4)
           , SameLine
           , ColorButton 14304 wornTabLabel (if activeTab == 2 then 0.2 else 0.4) (if activeTab == 2 then 0.7 else 0.4) (if activeTab == 2 then 0.2 else 0.4)
           , SameLine
           , ColorButton 14306 "Received" (if activeTab == 4 then 0.2 else 0.4) (if activeTab == 4 then 0.7 else 0.4) (if activeTab == 4 then 0.2 else 0.4)
           , Separator
           ] ++ viewContent
          ++ batchBar
        ++ [ EndWindow
           ]
        ++ propsPanel
        ++ ctxPanel
        ++ libCtxPanel
        ++ renamePanel

-- | The "Give To..." window: the people who were near when it opened ('GivePending', fixed by id) and,
-- once a name is clicked, the question that names the item and the person. Only that question's "Give"
-- sends. The question comes UNDER the list, which stays where it is, so a double click on a name can't
-- land on "Give". The height follows the content (Always: a first-use size would cut the question off).
-- Button IDs: 13039 = Give, 13040 = Cancel, 13041-13139 = a person
renderGivePicker :: GUIState -> InventoryState -> IO [UICmd]
renderGivePicker gs inv = do
  pending <- readIORef (invGivePending inv)
  names <- readIORef (gsNameCache gs)
  pure $ case pending of
    Nothing -> []
    Just gp ->
      let itemName = ieName (gpItem gp)
          personRow (idx, who) =
            Button (13041 + fromIntegral (idx :: Int))
                   (T.pack (maybe "(name loading)" id (giveName names who) ++ "##give" ++ show idx))
          question = case gpChosen gp of
            Nothing -> []
            Just who -> case giveName names who of
              Nothing -> [ UIText "This person's name hasn't loaded yet. Wait a moment." ]
              Just person ->
                [ if i == (0 :: Int) then UIText (T.pack l) else ColorText (T.pack l) 0.95 0.55 0.45
                | (i, l) <- zip [0 ..] (giveQuestion itemName person (gpNoCopy gp)) ]
                ++ [ Button 13039 "Give", SameLine ]
      in [ SetWindowSizeAlways 300 0
         , PanelSpec.panelWindowCommand "InventoryGivePicker"
         , ColorText (T.pack ("Give: " ++ itemName)) 0.8 0.8 0.2
         , Separator
         ] ++ (if null (gpPeople gp)
                 then [ ColorText "Nobody is near you" 0.5 0.5 0.5 ]
                 else [ BeginChild "##give_list" 0 200 False ]
                      ++ map personRow (zip [0 ..] (gpPeople gp))
                      ++ [ EndChild ])
         ++ [ Separator ]
         ++ question
         ++ [ Button 13040 "Cancel"
            , EndWindow
            ]

-- folderTypeIcon / assetTypeIcon / projectedInventoryIcon: moved unchanged to
-- Viewer.GUI.InventoryRows ([INVFILTER]), which the Browse rows and their oracle share.

{-# INLINE wornKindIcon #-}
wornKindIcon :: WornKind -> String
wornKindIcon WornObject = assetTypeIcon 6
wornKindIcon WornClothing = assetTypeIcon 5
wornKindIcon WornBodyPart = assetTypeIcon 13
wornKindIcon WornWearable = assetTypeIcon 5
wornKindIcon (WornUnsupported _ assetType) = assetTypeIcon assetType

-- | Human-readable asset type names for properties panel.
assetTypeName :: Int -> String
assetTypeName 0  = "Texture"
assetTypeName 1  = "Sound"
assetTypeName 2  = "Calling Card"
assetTypeName 3  = "Landmark"
assetTypeName 5  = "Clothing"
assetTypeName 6  = "Object"
assetTypeName 7  = "Notecard"
assetTypeName 10 = "Script"
assetTypeName 12 = "Bodypart"
assetTypeName 13 = "Bodypart"
assetTypeName 20 = "Animation"
assetTypeName 21 = "Gesture"
assetTypeName 24 = "Link"
assetTypeName 25 = "Folder Link"
assetTypeName 49 = "Material"
assetTypeName n  = "Type " ++ show n

-- | Render mute list panel.
renderMuteList :: GUIState -> IO [UICmd]
renderMuteList gs = do
  mutedSet <- readIORef (gsMuted gs)
  nameCache <- readIORef (gsNameCache gs)
  slots <- guiFriendSlots gs (Set.toList mutedSet)
  let mutedList = Set.toList mutedSet
      entries = map (\uuidStr ->
        let name = case Map.lookup uuidStr nameCache of
              Just n  -> n
              Nothing -> uuidStr
        in (uuidStr, name)) mutedList
      totalMuted = length entries
      entryCmds = concatMap (\(uuidStr, name) ->
        let slot = Map.findWithDefault 0 uuidStr slots   -- every row has a slot
            unmuteId = fromIntegral (W.unmuteButton slot) :: Word32
        in [ UIText (T.pack name)
           , Tooltip (T.pack uuidStr)
           , SameLine
           -- ImGui knows a button by its label: the person's slot, not the row, or a list that re-sorts between press
           -- and release unblocks somebody else.
           , Button unmuteId ("Unmute##ml" <> T.pack (show slot))
           ]
        ) entries
  let (mx, my) = panelCascadePos 2020
  return $ [ SetWindowPos mx my, PanelSpec.panelWindowCommand "MuteList"
           , ColorText (T.pack (show totalMuted ++ " muted")) 0.6 0.6 0.6
           , Separator
           , BeginChild "##mute_scroll" 0 0 False
           ] ++ entryCmds
        ++ [ EndChild, EndWindow ]

-- | Notification history panel: shows past toast notifications with color-coding.
renderNotifications :: GUIState -> IO [UICmd]
renderNotifications gs = do
  history <- readIORef (gsNotifyHistory gs)
  let entries = toList (Seq.reverse history)  -- newest first
      totalCount = length entries
      entryCmds = concatMap (\(timeStr, title, msg) ->
        let (tr, tg, tb) = notifTitleColor title
        in [ ColorText ("[" <> timeStr <> "] ") 0.4 0.4 0.4
           , SameLine
           , ColorText "\x2588 " tr tg tb  -- color accent
           , SameLine
           , ColorText title tr tg tb
             -- A cut line ends "..." (a bare cut read like a typo: "is delete", OB5 t0261).
           , ColorText ("  " <> (if T.length msg > 120 then T.take 117 msg <> "..." else msg)) 0.7 0.7 0.7
           ]
        ) entries
  dl <- readIORef (gsDockLayout gs)
  let (nx, ny) = panelCascadePos 2022
      -- A readable size on EVERY open (Envy 11-03): with none, the window opened ~115 px wide, the
      -- title read "No" and every entry showed only its time (OB4 t0262). SetWindowSize alone is
      -- FirstUseEver, which a narrow size saved in the layout file beats; it stays as the declared
      -- default ('floatSizeOnce' on a pull-out). NOT in a quarter-dock slot: the slot owns the size
      -- there ('applyDock' forces it once per geometry change), so an on-open size would pull the
      -- window out of its quadrant; 'placeWindow' also strips an on-open size from a docked list.
      openSize = case findSlotForPanel dl "Notifications" of
        Just _  -> []
        Nothing -> [ SetWindowSizeOnAppearance 440 300 ]
  return $ [ SetWindowPos nx ny, SetWindowSize 440 300 ] ++ openSize ++
           [ PanelSpec.panelWindowCommand "Notifications"
           , ColorText (T.pack (show totalCount ++ " notifications")) 0.6 0.6 0.6
           , SameLine
           , Button 10700 "Clear##notif"
           , Separator
           , BeginChild "##notif_scroll" 0 0 False
           ] ++ (if null entries
                 then [ColorText "(no notifications)" 0.4 0.4 0.4]
                 else entryCmds)
        ++ [ EndChild, EndWindow ]
  where
    -- Reuse toast color scheme for notification history
    notifTitleColor t
      | "Teleport"   `T.isInfixOf` t = (0.4, 0.8, 1.0)
      | "Friendship"  `T.isInfixOf` t = (0.5, 1.0, 0.5)
      | "Inventory"   `T.isInfixOf` t = (1.0, 0.7, 0.3)
      | "Group"        `T.isInfixOf` t = (0.7, 0.5, 1.0)
      | "online"       `T.isInfixOf` t = (0.4, 1.0, 0.4)
      | "offline"      `T.isInfixOf` t = (0.6, 0.6, 0.6)
      | "+L$"          `T.isPrefixOf` t = (0.3, 1.0, 0.3)
      | "L$ -"         `T.isPrefixOf` t = (1.0, 0.4, 0.4)
      | "Region"       `T.isInfixOf` t = (1.0, 0.3, 0.3)
      | "Watchlist"    `T.isInfixOf` t = (1.0, 1.0, 0.3)
      | "Parcel"       `T.isInfixOf` t = (0.6, 0.9, 0.7)
      | otherwise                       = (1.0, 0.8, 0.2)

-- | Currently Worn panel: lists all worn/attached items with Detach buttons.
-- Button IDs: 10600-10699 (detach), 23000 (save outfit), 23001 (open outfits)
renderWorn :: GUIState -> InventoryState -> IO [UICmd]
renderWorn gs inv = do
  wornState <- readIORef (invWornState inv)
  nodes <- readIORef (invNodes inv)
  index <- inventoryIndexOf inv nodes   -- [INV46] shared index: no whole rebuild per panel rebuild
  outfitName <- readIORef (gsOutfitNameInput gs)
  let -- PIN class: PIN_RENDER. Pure projection over one canonical snapshot;
      -- raw COF/outfit link records remain in invNodes.
      sorted = projectWornRows index wornState
      totalWorn = length sorted
      entryCmds = concatMap (\(idx, row) ->
        let detachId = 10600 + fromIntegral idx :: Word32
            icon = wornKindIcon (wrKind row)
        -- S3 GUI review M2 (2026-11-05): ButtonWrap on Detach / Save Outfit / Outfits. At 380x420 a long item
        -- name pushed Detach past the edge and Outfits never fit beside the input.
        in [ UIText (T.pack $ icon ++ " " ++ wrName row)
           , SameLine
           , ButtonWrap detachId ("Detach##wr" <> T.pack (show idx))
           ]
        ) (zip [0 :: Int ..] (take 99 sorted))
      saveRow = [ Separator
                , InputText (fromIntegral W.outfitName) (if T.null outfitName then "Outfit name..." else "")
                , SameLine, ButtonWrap (fromIntegral W.outfitSave) "Save Outfit"  -- B1: 23000 -> 32000
                , SameLine, ButtonWrap (fromIntegral W.outfitOpen) "Outfits"       -- B1: 23001 -> 32001
                ]
  -- S3 (2026-11-04): declared size + a 0.75x minimum (see renderFriends).
  -- S3 GUI review 2 (2026-11-05): the list FILLS the window and leaves 84 px for the save row, which is two
  -- rows at any width under ~430 (input, then the wrapped buttons). Measured on the S3R leg (row pitch 34 for
  -- a 26 px frame = ItemSpacing.y 8 in the live theme): 8 + separator 9 + 26 + 8 + 26 = 77, +7 slack. The
  -- first cut's 70 assumed spacing 4 and still drew an outer scrollbar (S3R t0212 / t0756 / t0780).
  return $ [ SetWindowSize 380 420, SetWindowMinSize 285 315
           , PanelSpec.panelWindowCommand "Worn"
           , ColorText (T.pack (show totalWorn ++ " items worn")) 0.6 0.6 0.6
           , Separator
           , BeginChild "##worn_scroll" 0 (-84) False
           ] ++ (if null sorted
                 then [ColorText "(nothing worn)" 0.4 0.4 0.4]
                 else entryCmds)
        ++ [ EndChild ] ++ saveRow ++ [ EndWindow ]

-- | Outfits panel (lane-OUTFIT O1): the account's outfits, read from My Outfits
-- on the server ('serverOutfitRows'), so every viewer on the account shows the
-- same list. Each row: name, item count (once its folder has been read), Wear
-- (replace what is worn), Add (keep what is worn), Update (save what is worn
-- into it), Rename (to the name box's text) and X (to Trash). The row buttons
-- index gsOutfitRowIds, written here every frame, so a click resolves to the
-- outfit this frame drew. PIN class: PIN_RENDER (a pure read of the tree).
-- Button IDs: WidgetIds outfitSave/outfitName and the row bands 32100-32599.
renderOutfits :: GUIState -> InventoryState -> IO [UICmd]
renderOutfits gs inv = do
  nodes <- readIORef (invNodes inv)
  fetched <- readIORef (invFetched inv)
  outfitName <- readIORef (gsOutfitNameInput gs)
  let outfits = take 99 (serverOutfitRows nodes fetched)
      myOutfitsKnown = maybe False (const True) (findMyOutfitsFolder nodes)
  writeIORef (gsOutfitRowIds gs) outfits
  let totalOutfits = length outfits
      entryCmds = concatMap (\(idx, outfit) ->
        let wid f = fromIntegral (f idx) :: Word32
            tag = T.pack (show idx)
            count = maybe "" (\n -> "(" <> T.pack (show n) <> (if n == 1 then " item)" else " items)")) (srvLinks outfit)
        -- ButtonWrap (as on the Worn panel): a button that would not fit on the line starts a new one,
        -- so a long outfit name or a narrow window never clips a button.
        in [ ColorText (srvName outfit) 0.9 0.9 0.6
           , SameLine, ColorText count 0.5 0.5 0.5
           , SameLine, ButtonWrap (wid W.outfitLoad) ("Wear##of" <> tag)
           , Tooltip "Replace what you are wearing with this outfit"
           , SameLine, ButtonWrap (wid W.outfitAdd) ("Add##of" <> tag)
           , Tooltip "Put this outfit on and keep what you are wearing"
           , SameLine, ButtonWrap (wid W.outfitUpdate) ("Update##of" <> tag)
           , Tooltip "Save what you are wearing now into this outfit"
           , SameLine, ButtonWrap (wid W.outfitRename) ("Rename##of" <> tag)
           , Tooltip "Rename it to the name typed in the box above"
           , SameLine, ButtonWrap (wid W.outfitDelete) ("X##of" <> tag)
           , Tooltip "Delete this outfit (it goes to Trash)"
           ]
        ) (zip [0 :: Int ..] outfits)
      nameRow = [ InputText (fromIntegral W.outfitName) (if T.null outfitName then "Outfit name..." else "")
                , SameLine, ButtonWrap (fromIntegral W.outfitSave) "Save Outfit"
                ]
      emptyText
        | not myOutfitsKnown = "(your outfits are still loading)"
        | otherwise = "(no outfits on your account yet: type a name above and press Save Outfit)"
  let (ox, oy) = panelCascadePos 2026
  -- S3 rule (see renderFriends): a declared size + a 0.75x minimum, scaled by the UI scale (s3ScaledPanels).
  -- It had none: at a 1152 px window ImGui opened it narrow, Save Outfit clipped to "Sav" and the list
  -- showed one of three outfits (Envy LOOK, land2 E1 t0024 / t0048 / t0080).
  return $ [ SetWindowPos ox oy, SetWindowSize 440 420, SetWindowMinSize 330 315
           , PanelSpec.panelWindowCommand "Outfits" ]
        ++ nameRow
        ++ [ ColorText (T.pack (show totalOutfits ++ (if totalOutfits == 1 then " outfit" else " outfits")
                                ++ " on your account")) 0.6 0.6 0.6
           , Separator
           , BeginChild "##outfits_scroll" 0 0 False
           ] ++ (if null outfits
                 then [ColorText emptyText 0.4 0.4 0.4]
                 else entryCmds)
        ++ [ EndChild, EndWindow ]

-- | Recent Items panel: shows last N items received/created (newest first).
renderRecentItems :: InventoryState -> IO [UICmd]
renderRecentItems inv = do
  recentSeq <- readIORef (invRecentItems inv)
  wornState <- readIORef (invWornState inv)
  nodes <- readIORef (invNodes inv)
  inventoryIndex <- inventoryIndexOf inv nodes   -- [INV46] shared index: no whole rebuild per panel rebuild
  let items = toList recentSeq
      totalCount = length items
      entryCmds = concatMap (\(_idx, entry) -> case entry of
        item@InvEntryItem{} ->
          let projected = projectInventoryEntry inventoryIndex item
              icon = projectedInventoryIcon projected
              worn = if inventoryEntryWorn inventoryIndex wornState item then " (worn)" else ""
          in [ ColorText (T.pack $ icon ++ " " ++ pirName projected ++ worn)
                  (if null worn then 0.8 else 0.5) 0.8 (if null worn then 0.8 else 1.0)
             ]
        _ -> []
        ) (zip [0 :: Int ..] items)
  -- S3 (2026-11-04): declared size + a 0.75x minimum (see renderFriends).
  return $ [ SetWindowSize 360 360, SetWindowMinSize 270 270
           , PanelSpec.panelWindowCommand "RecentItems"
           , ColorText (T.pack (show totalCount ++ " recent items")) 0.6 0.6 0.6
           , SameLine
           , Button 10800 "Clear"
           , Separator
           , BeginChild "##recent_scroll" 0 0 False
           ] ++ (if null items
                 then [ColorText "(no recent items)" 0.4 0.4 0.4]
                 else entryCmds)
        ++ [ EndChild, EndWindow ]

-- | About Land panel: shows current parcel details.
renderAboutLand :: GUIState -> Float -> IO [UICmd]
renderAboutLand gs winH = do
  pName <- readIORef (gsParcelName gs)
  pDesc <- readIORef (gsParcelDesc gs)
  musicURL <- readIORef (gsParcelMusicURL gs)
  pg <- readIORef (gsParcelGeneral gs)
  regionName <- readIORef (gsRegionNameCache gs)
  -- Owner/Group: a name when known (asked for once when the parcel data arrived,
  -- Viewer.NameLookup), else the UUID. The UUID stays on hover and behind Copy.
  resolve <- guiPartyResolver gs
  let unknown = "(unknown)"
      -- Viewer.GUI.LandRows: a long name wraps the Copy button to a new line, never clips it.
      partyRow = LandRows.aboutLandPartyRow
      catName = maybe "(unknown)" (parcelCategoryName . fromIntegral) (PMC.pgCategory pg)
      flagRow label val = [ TableNextCol, ColorText label 0.6 0.6 0.6
                          , TableNextCol, UIText val ]
  let (ax, ay) = panelCascadePos 2024
  -- General = the parcel details as before; Media = Viewer.GUI.ParcelMediaForm (lane-ALPHA 10-24).
  let general = [ ColorText pName 1.0 1.0 0.5
           , ColorText ("Region: " <> regionName) 0.6 0.6 0.6
           , Separator
           , TableBegin 0 "##land_tbl" 2
           ] ++ partyRow "Owner" 20240 (NL.ownerLabel resolve pg)
             ++ partyRow "Group" 20241 (NL.groupLabel resolve pg)
             ++ flagRow "Area" (maybe unknown (\a -> T.pack (show a ++ " sq m")) (PMC.pgArea pg))
             ++ flagRow "Category" (T.pack catName)
             ++ flagRow "For Sale" (T.pack (PMC.parcelForSaleText pg))
             ++ [ TableEnd, Separator ]
             -- Blank-only counts as none (the parcel toast skips " " too).
             -- uiTextFull: a desc is up to 255 bytes and one UIText keeps only 127.
             ++ (if T.null (T.strip pDesc) then [] else [ColorText "Description" 0.6 0.6 0.6] ++ uiTextFull pDesc ++ [Separator])
             ++ [ ColorText "Permissions" 0.6 0.6 0.6 ]
             ++ [ TableBegin 0 "##land_perm" 2 ]
             ++ concat [ flagRow (T.pack label) (T.pack (PMC.parcelPermAnswer (PMC.pgFlags pg) r))
                       | r@(label, _, _, _) <- PMC.parcelPermRows ]
             ++ [ TableEnd, Separator ]
             ++ (if T.null musicURL then []
                 else ColorText "Music:" 0.6 0.6 0.6
                      : [ ColorText musicURL 0.5 0.8 1.0 ])
  tabs <- PMF.aboutLandTabs general
  uiS <- readIORef (gsUiScale gs)
  sizeCmd <- PMF.aboutLandSize uiS (winH - ay - 50 * uiS)  -- 50: the bottom bar is ~45 px at scale 1
  return $ [ SetWindowPos ax ay, sizeCmd, PanelSpec.panelWindowCommand "AboutLand" ] ++ tabs ++ [ EndWindow ]

-- | Music Player panel: volume, play/stop, mute, track info.
-- Button IDs: 19100 (play/stop), 19101 (volume slider), 19102 (mute)
{-# INLINE renderMusicPlayer #-}
renderMusicPlayer :: GUIState -> IO [UICmd]
renderMusicPlayer gs = do
  musicURL   <- readIORef (gsParcelMusicURL gs)
  musicMuted <- readIORef (gsParcelMusicMuted gs)
  musicVol   <- readIORef (gsMusicVolume gs)
  playing    <- readIORef (gsMusicPlaying gs)
  parcel     <- readIORef (gsParcelName gs)
  let (cx, cy) = panelCascadePos 2044
      hasMusic = not (T.null musicURL)
      statusText
        | musicMuted = "Muted"
        | not hasMusic = "No stream"
        | playing = "Playing"
        | otherwise = "Stopped"
      statusColor
        | musicMuted = (0.6, 0.3, 0.3)
        | playing = (0.3, 0.8, 0.3)
        | otherwise = (0.5, 0.5, 0.5)
      (sR, sG, sB) = statusColor
      -- Truncate long URLs for display
      urlDisplay = if T.length musicURL > 50
                   then T.take 47 musicURL <> "..."
                   else musicURL
  return $
    [ SetWindowPos cx cy
    , SetWindowSize 320 220
    , PanelSpec.panelWindowCommand "Music"
    -- Status line
    , ColorText statusText sR sG sB
    , SameLine, ColorText ("  " <> parcel) 0.4 0.4 0.4
    , Separator
    -- Play/Stop + Mute controls
    ] ++ (if hasMusic
      then [ if playing && not musicMuted
             then ColorButton 19100 "Stop" 0.6 0.15 0.15
             else Button 19100 "Play"
           , SameLine
           , if musicMuted
             then ColorButton 19102 "Unmute" 0.6 0.15 0.15
             else Button 19102 "Mute"
           , Separator
           -- Volume slider
           , UIText "Volume"
           , SliderFloat 19101 "##music_vol" musicVol 0.0 1.0
           , Separator
           -- Stream URL
           , ColorText "Stream:" 0.5 0.5 0.5
           , ColorText urlDisplay 0.5 0.8 1.0
           ]
      else [ ColorText "No parcel music stream available" 0.5 0.5 0.5
           , Separator
           , ColorText "Visit a parcel with streaming music" 0.4 0.4 0.4
           , ColorText "to see controls here." 0.4 0.4 0.4
           ])
    ++ [ EndWindow ]

-- | Map parcel category int to human-readable name.
parcelCategoryName :: Int -> String
parcelCategoryName 0 = "None"
parcelCategoryName 1 = "Linden"
parcelCategoryName 2 = "Adult"
parcelCategoryName 3 = "Arts & Culture"
parcelCategoryName 4 = "Business"
parcelCategoryName 5 = "Educational"
parcelCategoryName 6 = "Gaming"
parcelCategoryName 7 = "Hangout"
parcelCategoryName 8 = "Newcomer Friendly"
parcelCategoryName 9 = "Parks & Nature"
parcelCategoryName 10 = "Residential"
parcelCategoryName 11 = "Shopping"
parcelCategoryName _ = "Other"

-- | Region Info panel: sim stats + region/parcel overview in one view.
renderRegionInfo :: GUIState -> PanelContext -> IO [UICmd]
renderRegionInfo gs ctx = do
  simF <- readIORef (gsSimFPS gs)
  physF <- readIORef (gsPhysFPS gs)
  tdil <- readIORef (gsTimeDilation gs)
  ascr <- readIORef (gsActiveScripts gs)
  aobj <- readIORef (gsActiveObjects gs)
  pName <- readIORef (gsParcelName gs)
  traffic <- readIORef (gsParcelTraffic gs)
  let region = pcRegionName ctx
      fps = pcFps ctx
      avCount = pcAvatarCount ctx
      objCount = pcObjectCount ctx
      draws = pcDrawCalls ctx
      access = case pcSimAccess ctx of
        13 -> "PG"; 21 -> "Mature"; 42 -> "Adult"; _ -> "Unknown"
      infoRow lbl val = [TableNextCol, ColorText lbl 0.6 0.6 0.6, TableNextCol, UIText val]
      healthColor
        | tdil >= 0.95 = (0.2, 1.0, 0.2)
        | tdil >= 0.70 = (1.0, 0.8, 0.2)
        | otherwise    = (1.0, 0.3, 0.3)
      (hR, hG, hB) = healthColor
      healthLabel = if tdil >= 0.95 then "Good" else if tdil >= 0.70 then "Degraded" else "Poor"
  let (rx, ry) = panelCascadePos 2027
  return $ [ SetWindowPos rx ry, PanelSpec.panelWindowCommand "RegionInfo"
           , ColorText region 1.0 1.0 0.5
           , SameLine, ColorText (" [" <> T.pack access <> "]") 0.5 0.7 1.0
           , Separator
           -- Sim health bar
           , ColorText ("Health: " <> healthLabel) hR hG hB
           , ProgressBar (realToFrac (max 0 (min 1 tdil))) (T.pack (show (round (tdil * 100) :: Int) ++ "%"))  -- MAP-12: clamp bar to [0,1] (tdil can exceed 1.0)
           , Separator
           -- Stats table
           , TableBegin 0 "##rinfo_tbl" 2
           ] ++ infoRow "Sim FPS" (T.pack (show (round simF :: Int)))
             ++ infoRow "Physics FPS" (T.pack (show (round physF :: Int)))
             ++ infoRow "Time Dilation" (T.pack (show (round (tdil * 100) :: Int) ++ "%"))
             ++ infoRow "Active Scripts" (T.pack (show ascr))
             ++ infoRow "Active Objects" (T.pack (show aobj))
             ++ infoRow "Client FPS" (T.pack (show (round fps :: Int)))
             ++ infoRow "Avatars" (T.pack (show avCount))
             ++ infoRow "Scene Objects" (T.pack (show objCount))
             ++ infoRow "Draw Calls" (T.pack (show draws))
             ++ [TableEnd, Separator]
             ++ (if T.null pName then []
                 else [ColorText "Parcel:" 0.6 0.6 0.6, SameLine, UIText (" " <> pName)])
             ++ (if traffic > 0
                 then [ColorText ("Traffic: " <> T.pack (show (round traffic :: Int))) 0.5 0.5 0.5]
                 else [])
        ++ [ EndWindow ]

-- | Big centered overlay warning when region restart is imminent (< 60s).
{-# INLINE renderRestartWarning #-}
renderRestartWarning :: GUIState -> Float -> Float -> Float -> IO [UICmd]
renderRestartWarning gs userS winW topY = do
  deadline <- readIORef (gsRegionRestart gs)
  case deadline of
    Nothing -> return []
    Just dl -> do
      now <- getCurrentTime
      let secsLeft = round (diffUTCTime dl now) :: Int
      if secsLeft > 60 || secsLeft <= 0
        then return []
        else do
          let mins = secsLeft `div` 60
              secs = secsLeft `mod` 60
              timeStr = T.pack $ show mins <> ":" <> (if secs < 10 then "0" else "") <> show secs
              urgency = if secsLeft <= 15 then 1.0 else 0.8 :: Float
              boxW = 340 * userS
              boxH = 70 * userS
              boxX = (winW - boxW) / 2
          -- The box is dark red in every theme, so its two lines keep their own light colours too: a light
          -- theme's inks could not be read on it.
          return [ SetWindowPosAlways boxX (max 60 (topY + 6 * userS))
                 , SetWindowSizeAlways boxW boxH
                 , PanelSpec.panelWindowCommand "RestartWarning"
                 , DrawRectFilled 0 0 boxW boxH (0.6 * urgency) 0.05 0.05
                 , ColorTextAtomicExact ("REGION RESTART IN " <> timeStr) 0.97 0.68 0.73
                 , ColorTextAtomicExact "Teleport to safety now!" 0.92 0.73 0.33
                 , EndWindow
                 ]

-- | [CAPTURE] 2026-12-13 (lane-DEVTOOLS, Envy GO sec 1-4): while a network capture file is open,
-- a red REC badge sits top-right under the menu bar, so the person at the keyboard always knows
-- the session is being recorded and whether the privacy filter is on (it is forced on in a
-- capture-only build; a dev build can opt out). '####' window: no background, no inputs, so the
-- rect is drawn first and the text sits on it. Builds without BG_CAPTURE answer a constant
-- Nothing from 'NetCap.captureBadge': the badge never draws there.
-- Part c (Envy 2026-12-13): when a recording was asked for under Wine (Linux), no file opens and
-- the same badge slot shows a grey "not supported on Linux yet" note instead, so the person
-- knows why nothing is recording. Builds without BG_CAPTURE answer False there too.
renderRecBadge :: Float -> Float -> Float -> IO [UICmd]
renderRecBadge userS winW topY = do
  badge <- NetCap.captureBadge
  blocked <- NetCap.captureRecordBlocked
  -- [SEAL] fail closed: no seal key for this Windows user = no recording at all (SEAL_SPEC r2 section 2)
  keyBlocked <- NetCap.captureKeyBlocked
  sealOn <- maybe False (const True) <$> NetCap.captureSealKey
  -- 2026-12-25 (lane-DEVTOOLS, THEME found it): the box keeps its dark colour in every look, so its words must not be
  -- remapped by the look (CaliGirl / CottageGirl made them dark on dark red). The words get their own place in the box:
  -- the look's window padding pushed them over its lower edge.
  let boxW = 370 * userS
      boxH = 32 * userS
      badgeWindow (fr, fg, fb) label =
        [ SetWindowPosAlways (winW - boxW - 8 * userS) (topY + 6 * userS)
        , SetWindowSizeAlways boxW boxH
        , PanelSpec.panelWindowCommand "RecBadge"
        , DrawRectFilled 0 0 boxW boxH fr fg fb
        , SetCursorPos (12 * userS) (7 * userS)
        , ColorTextAtomicExact label 1.0 0.9 0.9
        , EndWindow
        ]
  pure $ case badge of
    Nothing
      | blocked    -> badgeWindow (0.30, 0.30, 0.30) "Recording isn't supported on Linux yet"
      | keyBlocked -> badgeWindow (0.30, 0.30, 0.30) "Recording unavailable (key store)"
      | otherwise  -> []
    Just privacyOn | sealOn ->
      badgeWindow (0.55, 0.0, 0.0)
        (if privacyOn then "REC  recording (privacy filter on, assets sealed)"
                      else "REC  recording (privacy filter OFF, assets sealed)")
    Just privacyOn ->
      badgeWindow (0.55, 0.0, 0.0)
        (if privacyOn then "REC  recording (privacy filter on)"
                      else "REC  recording (privacy filter OFF)")

-- | Render toast notifications stacked from top-right, color-coded by type.
--
-- Placement (lane-ALPHA 2026-11-01): every toast is a FitToastAt window. That sets its
-- position every frame and never saves it (a toast used to restore the position saved in
-- the layout file, e.g. x=1540 from a 1920-wide window, and ImGui then pulled it back to a
-- 28 px strip at the right edge of a smaller window). The engine clamps the whole toast
-- inside the work band (below the status row, above the bottom bar; the client if there is
-- no band), caps its height at the band (it scrolls), and stacks toast N directly under
-- toast N-1 by their real heights. Toasts past the band bottom form a pile in which each
-- older toast's title bar shows above the newer one (a click on it brings it forward), and
-- the newest toast is always in front.
renderToasts :: GUIState -> Float -> Float -> IO [UICmd]
renderToasts gs winW winH = do
  allToasts <- guiGetToasts gs
  -- MISC-2: cap render to the most-recent 12. Toasts are newest-first
  -- (guiAddToast prepends), so `take 12` keeps the newest.
  -- A stack taller than the band piles up at its bottom edge: the
  -- newest toast of the pile is whole, and each older one shows its title bar.
  let toasts = take 12 allToasts
  if null toasts
    then return []
    else return $ concat $ zipWith renderOneToast [0..] toasts
  where
    renderOneToast :: Int -> ToastNotification -> [UICmd]
    renderOneToast idx toast =
      let topY = 58 * panelGeometryScale :: Float
          -- Toast 0 at the top; every later one asks for y < 0 = "under the previous one".
          yPos = if idx == 0 then topY else negate topY
          xPos = max 0 (winW - 380)
          dismissId = fromIntegral (W.toastButton (fromIntegral (tnId toast)) W.ToastDismiss) :: Word32
          actionBtns = concatMap (\a -> [Button (taId a) (taLabel a), SameLine]) (tnActions toast)
          title = tnTitle toast
          -- Color-code by toast type based on title
          (tr, tg, tb) = toastTitleColor title
          -- Left accent bar color indicator
          accentBar = [ ColorText "\x2588" tr tg tb, SameLine ]
          -- An object's offer stays pending after its toast goes (the Alerts button opens it), so
          -- its toast's close button says "Later", not "Dismiss" (Envy 11-03).
          dismissLabel = if title == T.pack IMD.objectOfferTitle then "Later" else "Dismiss"
          buttons = actionBtns ++ [ Button dismissId dismissLabel ]
          textThenButtons = uiTextFull (tnMessage toast) ++ [ Separator ] ++ buttons
          -- A Script Permission toast lists one line per asked permission (up to 17 named ones),
          -- which can be taller than the window. It draws the DEBIT warning + "<object> requests:"
          -- first, then Grant / Deny / Dismiss, then the list (which may scroll): the buttons are
          -- never under a scrollbar and never before the warning. The split comes from the mask
          -- in the toast payload (Viewer.ScriptPermissions); every other toast is text-then-buttons.
          body = case title of
            "Script Permission"
              | Just (_, _, mask) <- SP.decodeScriptPermPayload (tnData toast)
              , Just (hd, lst) <- SP.scriptPermBodySplit mask (T.unpack (tnMessage toast))
              -> uiTextFull (T.pack hd) ++ buttons ++ [ Separator ] ++ uiTextFull (T.pack lst)
            _ -> textThenButtons
      in [ FitToastAt xPos yPos winW winH
         , SetWindowSizeAlways 370 0   -- after a fit: pins the width; the height fits the content
           -- Named by the toast's own id, not its list index: a new toast is prepended, and an
           -- index name would make every visible toast a new window (one hidden frame each).
         , PanelSpec.panelWindowWithTitle "Toast" (title <> "##toast_" <> T.pack (show (tnId toast)))
         ]
      ++ accentBar
      ++ [ ColorText title tr tg tb ]
      ++ body
      ++ [ EndWindow ]
    -- | Color for toast title based on notification type.
    toastTitleColor :: Text -> (Float, Float, Float)
    toastTitleColor t
      | "Teleport"   `T.isInfixOf` t = (0.4, 0.8, 1.0)  -- cyan for TP
      | "Friendship"  `T.isInfixOf` t = (0.5, 1.0, 0.5)  -- green for friend requests
      | "Inventory"   `T.isInfixOf` t = (1.0, 0.7, 0.3)  -- orange for inventory
      | "Group"        `T.isInfixOf` t = (0.7, 0.5, 1.0)  -- purple for groups
      | "online"       `T.isInfixOf` t = (0.4, 1.0, 0.4)  -- bright green for online
      | "offline"      `T.isInfixOf` t = (0.6, 0.6, 0.6)  -- grey for offline
      | "+L$"          `T.isPrefixOf` t = (0.3, 1.0, 0.3)  -- green for L$ gain
      | "L$ -"         `T.isPrefixOf` t = (1.0, 0.4, 0.4)  -- red for L$ loss
      | "Region"       `T.isInfixOf` t = (1.0, 0.3, 0.3)  -- red for region restart
      | "Watchlist"    `T.isInfixOf` t = (1.0, 1.0, 0.3)  -- yellow for watchlist
      | "Parcel"       `T.isInfixOf` t = (0.6, 0.9, 0.7)  -- mint for parcel change
      | "Offer"        `T.isInfixOf` t = (1.0, 0.7, 0.3)  -- orange for offers
      | "Declined"     `T.isInfixOf` t = (0.8, 0.5, 0.5)  -- muted red for declined
      | otherwise                       = (1.0, 0.8, 0.2)  -- default gold

-- | Main menu bar: View, Avatar, World, Help + sound controls on right.
renderMenuBar :: GUIState -> PanelContext -> Map.Map Text Bool -> IO [UICmd]
renderMenuBar gs ctx panels = do
  soundMuted <- readIORef (gsWorldSoundMuted gs)
  musicMuted <- readIORef (gsParcelMusicMuted gs)
  chatOvl <- readIORef (gsChatOverlay gs)
  -- Theme: the ENGINE is the source of truth (F8 cycles it engine-side without
  -- telling Haskell). Sync the cached IORef + persistence here — the menu bar
  -- renders every frame, so gsUiTheme is always fresh for everyone else and an
  -- F8-chosen theme survives relaunch. (yeuph 2026-07-03)
  uiTheme <- do
    engTheme <- fromIntegral <$> rendererGetTheme
    cached <- readIORef (gsUiTheme gs)
    when (engTheme /= cached) $ do
      writeIORef (gsUiTheme gs) engTheme
      saveUiTheme engTheme
    pure engTheme
  let chk name = Map.findWithDefault False name panels
      wW = pcWinWidth ctx
      -- Format menu item label with hotkey hint and active indicator
      mi label hotkey active =
        let prefix = if active then "[" <> label <> "]" else label
        in if T.null hotkey then prefix
           else prefix <> "  " <> hotkey
      -- Communicate: chat, IMs, people
      commItems =
        [ MenuItem 7101 (mi "Chat"         "Ctrl+H" (chk "Chat"))      True
        , MenuItem 7104 (mi "IMs"          "Ctrl+T" (chk "IM"))        True
        , MenuItem 7132 (mi "Group Chat"   ""       (chk "GroupChat")) True
        , MenuItem 7128 (mi "Chat Overlay" ""       chatOvl)           True
        , Separator
        , MenuItem 7102 (mi "Friends"      ""       (chk "Friends"))    True
        , MenuItem 7103 (mi "Nearby"       "Ctrl+N" (chk "Nearby"))     True
        , MenuItem 7105 (mi "Groups"       "Ctrl+G" (chk "Groups"))     True
        , MenuItem 7119 (mi "Mute List"    ""       (chk "MuteList"))   True
        ]
      -- World: navigation, search, map
      worldItems =
        [ MenuItem 7107 (mi "Minimap"       "Ctrl+M" (chk "Minimap"))    True
        , MenuItem 7309 (mi "World Map"     ""       (chk "WorldMap"))   True
        , MenuItem 7115 (mi "Landmarks"     "Ctrl+L" (chk "Landmarks"))  True
        , MenuItem 7150 (mi "Environment"   ""       (chk "Environment")) True
        , Separator
        , MenuItem 7140 (mi "Search"        "Ctrl+F" (chk "Search"))     True
        , MenuItem 7108 (mi "Area Search"   "Ctrl+B" (chk "AreaSearch")) True
        , MenuItem 7305 (mi "Event Search"  ""       (chk "EventSearch")) True
        , MenuItem 7307 (mi "People Search" ""       (chk "PeopleSearch")) True
        , MenuItem 7308 (mi "Places Search" ""       (chk "PlacesSearch")) True
        , MenuItem 7123 (mi "Quick Find"    ""       (chk "QuickSearch")) True
        , Separator
        , MenuItem 7124 (mi "About Land"    ""       (chk "AboutLand"))  True
        , MenuItem 7126 (mi "Region Info"   ""       (chk "RegionInfo")) True
        , MenuItem 7136 (mi "Music Player" ""      (chk "Music"))     True
        , MenuItem 7139 (mi "On Air"      ""      (chk "DJ"))        True
        , Separator
        , MenuItem 7303 "Teleport Home"  True
        ]
      -- Avatar: movement, inventory, appearance
      avatarItems =
        [ MenuItem 7201 "Fly"   True
        , MenuItem 7202 "Stand" True
        , MenuItem 7203 "Sit"   True
        , Separator
        , MenuItem 7106 (mi "Inventory"     "Ctrl+I" (chk "Inventory"))  True
        , MenuItem 7120 (mi "Worn"          ""       (chk "Worn"))       True
        , MenuItem 7125 (mi "Outfits"       ""       (chk "Outfits"))    True
        , MenuItem 7121 (mi "Recent Items"  ""       (chk "RecentItems")) True
        , Separator
        , MenuItem 7135 (mi "My avatar"     ""       (chk "AvatarEditor")) True
        ]
      -- Build: tools, mesh, land
      buildItems =
        [ MenuItem 7133 (mi "Build Tools"   ""  (chk "BuildTools")) True
        , MenuItem 7134 (mi "Land Tools"    ""  (chk "LandTools"))  True
        , Separator
        , MenuItem 7304 (mi "Upload a model (check only)" "" (chk "MeshUpload")) True
        ]
      -- Develop: diagnostics, settings, advanced
      developItems =
        [ MenuItem 7109 (mi "Console"       "Ctrl+J" (chk "Console"))    True
        , MenuItem 7110 (mi "Perf"          "Ctrl+P" (chk "Perf"))       True
        , MenuItem 7111 (mi "Network"       "Ctrl+K" (chk "Network"))    True
        , MenuItem 7112 (mi "Derender"      ""       (chk "Derender"))   True
        , MenuItem 7113 (mi "Status Bar"    ""       (chk "StatsBar"))   True
        , MenuItem 7138 (mi "Panels Bar"    ""       (chk "Panels"))     True  -- toggle the docked Panels bar (renderPanelControl)
        , MenuItem 7141 (mi "Bottom Toolbar" ""      (chk "Toolbar"))    True  -- toggle the bottom toolbar (renderBottomBar)
        , Separator
        , MenuItem 7118 (mi "Preferences"   "Ctrl+," (chk "Preferences")) True
        , MenuItem 7130 (mi "Voice"         ""       (chk "Voice"))      True
        , MenuItem 7127 (mi "Quick Actions" ""       (chk "QuickActions")) True
        , MenuItem 7137 (mi "RLV"           ""       (chk "RLV"))        True  -- M3: RLV = WidgetIds.menuRLV (7137); was 7136, double-bound with Music
        , MenuItem 7131 (mi "BabyGrid"      ""       (chk "BabyGrid"))   True
        ]
      helpItems =
        [ MenuItem 7405 (mi "Controls" "F1" False) True
        , MenuItem 7409 "Camera guide" True   -- [CAMGUIDE]
        , MenuItem 7403 "Chat commands" True
        , MenuItem 7401 "About" True
        ]
      -- Sound controls: right-aligned in the menu bar. ON = the theme's accent,
      -- OFF = a neutral chip darker than the menu bar (theme-aware, so the pair
      -- stops fighting the palette — yeuph 2026-07-03). Reservation widened for
      -- the real 20px font (the old fixed 130 clipped the second one off the window edge).
      (onCol, offCol) = case uiTheme of
        0 -> ((0.95, 0.62, 0.78), (0.90, 0.84, 0.87))  -- CaliGirl light: pastel pink / pale rose-gray
        1 -> ((0.66, 0.57, 0.44), (0.80, 0.74, 0.62))  -- CottageGirl: deep honey / recessed parchment
        _ -> ((0.2, 0.5, 0.2), (0.086, 0.086, 0.094))  -- GothGirl: "on" (the engine draws this green as the selected-tab gray) / window black (yeuph)
      (sR, sG, sB) = if soundMuted then offCol else onCol
      (mR, mG, mB) = if musicMuted then offCol else onCol
      rightControls =
        [ SameLineAt (wW - 215)
        , ColorButton 7011 "Sound" sR sG sB
        , Tooltip (if soundMuted then "Sounds OFF" else "Sounds ON")
        , SameLine
        , ColorButton 7012 "Music" mR mG mB
        , Tooltip (if musicMuted then "Music OFF" else "Music ON")
        ]
  return $ [ MenuBarBegin
           , MenuBegin "Communicate"
           ] ++ commItems ++
           [ MenuEnd
           , MenuBegin "World"
           ] ++ worldItems ++
           [ MenuEnd
           , MenuBegin "Avatar"
           ] ++ avatarItems ++
           [ MenuEnd
           , MenuBegin "Build"
           ] ++ buildItems ++
           [ MenuEnd
           , MenuBegin "Develop"
           ] ++ developItems ++
           [ MenuEnd
           , MenuBegin "Help"
           ] ++ helpItems ++
           [ MenuEnd
           ] ++ rightControls ++
           [ MenuBarEnd
           ]

-- | Sample the real GUI snapshot; the pure view owns omission and action gating.
{-# INLINE renderStatusBar #-}
renderStatusBar :: GUIState -> PanelContext -> IO [UICmd]
renderStatusBar gs ctx = do
  rawScale <- readIORef (gsUiScale gs)
  ourAgent <- readIORef (gsOurAgentId gs)
  let haveSession = statusSessionKnown ourAgent
  balanceKnown <- readIORef (gsBalanceKnown gs)
  balance <- readIORef (gsBalance gs)
  simFps <- readIORef (gsSimFPS gs)
  musicMuted <- readIORef (gsParcelMusicMuted gs)
  playerPosition <- readIORef (gsCamPosCache gs)
  hudsHidden <- readIORef hudsHiddenRef
  textHidden <- readIORef objectTextHiddenRef
  sessions <- readIORef (gsIMSessions gs)
  drawDist <- readIORef (gsDrawDistance gs)
  nearbyAvs <- readIORef (gsNearby gs)
  nearbySelf <- readIORef (gsNearbyYouIdx gs)
  pending <- readIORef (gsPendingNotifs gs)
  history <- readIORef (gsNotifyHistory gs)
  seated <- readIORef (gsSelfSeated gs)
  animGranted <- readIORef (gsAnimGranted gs)
  now <- getCurrentTime
  workAreaTop <- getWorkAreaTop
  -- Frame data is unavailable before the first submitted world frame. Finite/
  -- positive timing checks live in statusCommands; a sampled object zero is valid.
  let sampled value = if pcFrameCount ctx > 0 then Just value else Nothing
      snapshot = StatusSnapshot
        { statusHasSession = haveSession
        , statusRegion = pcRegionName ctx
        , statusParcel = pcParcelName ctx
        , statusNow = now
        , statusStarted = if haveSession then Just (gsSessionStart gs) else Nothing
        , statusFps = sampled (pcFps ctx)
        , statusFrameMs = sampled (pcFrameMs ctx)
        , statusObjects = sampled (pcObjectCount ctx)
        , statusNearby = statusNearbyCount (length nearbyAvs) nearbySelf
        , statusDrawDistance = Just drawDist
        , statusHudsHidden = hudsHidden
        , statusTextHidden = textHidden
        , statusPending = length pending
        , statusHistory = Seq.length history
        , statusUnread = sum (map isUnread (Map.elems sessions))
        -- Legacy cache name: OpenGirl writes predictedPosRef here BEFORE
        -- the camera/eye offset. Use that real player position, not pcCamPos
        -- or the quantized Nearby coarse-location samples.
        , statusPosition = sampled playerPosition
        , statusMaturity = Just (fromIntegral (pcSimAccess ctx))
        , statusBalance = if balanceKnown then Just balance else Nothing
        , statusSimFps = Just simFps -- nonpositive startup/default timings are omitted
        , statusMusicMuted = Just musicMuted
        , statusGetUp = Just (seated || animGranted)
        }
  pure (statusCommands rawScale (pcWinWidth ctx) workAreaTop snapshot)

-- | DJ Mode dock (Phase 1a, read-only wedge): now-playing + listeners + on-parcel
-- count, sourced zero-config from the parcel Music URL's stream stats endpoint
-- (see Viewer.GUI.DJStats). A normal dockable window — dock it to the bottom edge
-- for the "DJ deck" feel. Announce / stream-switcher / health-probe land in 1b.
-- (dj-panel 2026-06-21)
renderDJPanel :: GUIState -> PanelContext -> IO [UICmd]
renderDJPanel gs ctx = do
  djScale <- readIORef (gsUiScale gs)
  forceDJ <- atomicModifyIORef' (Broadcast.bcSelectTab (gsBroadcast gs)) (\x -> (False,x))
  let dj = gsDJ gs
  nowPlaying <- readIORef (djNowPlaying dj)
  listeners  <- readIORef (djListeners dj)
  musicOff   <- readIORef (gsParcelMusicMuted gs)
  peak       <- readIORef (djPeak dj)
  bitrate    <- readIORef (djBitrate dj)
  statsOk    <- readIORef (djStatsOk dj)
  statsUrl   <- readIORef (djStatsUrl dj)
  optIn      <- readIORef (djAnnounceOptIn dj)
  shout      <- readIORef (djAnnounceShout dj)
  musicUrl   <- readIORef (gsParcelMusicURL gs)
  nearby     <- readIORef (gsNearby gs)
  history    <- readIORef (djTrackHistory dj)
  spectrum   <- readIORef (djSpectrum dj)
  -- Live ICY (in-band) metadata: the station's own name/genre/home page, and
  -- whether this stream is actually sending it.
  icyStation <- readIORef (djStation dj)
  icyGenre   <- readIORef (djGenre dj)
  icyOk      <- readIORef (djIcyOk dj)
  chatNotify <- readIORef (djChatNotify dj)
  onAirW     <- getOnAirWidth   -- live panel content width (last frame) for responsive bars
  broadcastCommands <- Broadcast.renderBroadcast (gsBroadcast gs) djScale onAirW
  let onParcel = length nearby
      hasStream = not (T.null musicUrl)
      hasTitle  = not (T.null nowPlaying)
      streamHost
        | not hasStream = "(no stream on this parcel)"
        | otherwise =
            let noScheme
                  | "http://"  `T.isPrefixOf` musicUrl = T.drop 7 musicUrl
                  | "https://" `T.isPrefixOf` musicUrl = T.drop 8 musicUrl
                  | otherwise = musicUrl
            in T.takeWhile (/= '/') noScheme
      npText = if hasTitle then nowPlaying else "(no title yet)"
      peakStr = if peak >= 0 then "  (peak " <> T.pack (show peak) <> ")" else ""
      -- Station name: what the server calls itself, falling back to the host it
      -- is served from when it sent no icy-name.
      stationText
        | not (T.null icyStation) = icyStation
        | otherwise               = streamHost
      -- One line for the things ICY carries besides the title.
      detailText =
        let bits = [ g | g <- [icyGenre], not (T.null g) ]
                ++ [ T.pack (show bitrate) <> " kbps" | bitrate > 0 ]
        in T.intercalate "   |   " bits
      -- Where the title is coming from. The distinction is worth showing: ICY is
      -- live off the stream, the poller is a 15s stats-page read, and neither
      -- means the same thing when a title looks stale.
      sourceLine
        | not hasStream = ColorText "No stream set on this parcel." 0.6 0.6 0.6
        | icyOk         = ColorText "LIVE - now-playing from the stream (ICY)" 0.4 0.85 0.4
        | statsOk       = ColorText ("LIVE - stats via " <> endpointKind statsUrl) 0.4 0.85 0.4
        | otherwise     = ColorText "no now-playing yet (station sends neither in-band metadata nor stats)" 0.8 0.65 0.35
      -- Which stats endpoint answered (for the health readout)
      endpointKind u
        | "status-json" `T.isInfixOf` u = "icecast"
        | "7.html"      `T.isInfixOf` u = "shoutcast"
        | "currentsong" `T.isInfixOf` u = "shoutcast"
        | otherwise = "stream"
      -- Now-playing + announce row
      announceRow =
        [ Checkbox 23050 "Announce now-playing (opt-in)" optIn ]
        ++ if optIn && hasTitle
             then [ SameLine, Button 7060 "Announce"
                  , Tooltip "Send the current track title to local chat"
                  , SameLine, Checkbox 23051 "shout" shout ]
             else if optIn
             then [ SameLine, ColorText "(waiting for a track title...)" 0.6 0.6 0.6 ]
             else []
      -- Stream + health row
      healthLine
        | not hasStream = ColorText "No stream set on this parcel." 0.6 0.6 0.6
        | statsOk       = ColorText ("LIVE - stats via " <> endpointKind statsUrl) 0.4 0.85 0.4
        | musicOff      = ColorText "MUS is off: the station isn't asked. MUS on with volume 0 shows them." 0.8 0.65 0.35
        | otherwise     = ColorText "stats unavailable (server may hide or move them)" 0.8 0.65 0.35
      hereBadge = [ SameLine, ColorText (" |  HERE: " <> T.pack (show onParcel)) 0.4 0.8 0.4 ]
      listenerLine
        | not hasStream = [ UIText "Listeners: -" ] ++ hereBadge
        | statsOk =
            -- Bitrate is not repeated here: it sits with the genre in the
            -- station line above, where the rest of the stream facts are.
            [ UIText ("LISTENERS: " <> (if listeners >= 0 then T.pack (show listeners) else "-")
                       <> peakStr) ] ++ hereBadge
        | otherwise = [ UIText "Listeners: -" ] ++ hereBadge
      historyCmds = if null history
                      then [ ColorText "(no tracks yet)" 0.5 0.5 0.5 ]
                      else map (\t -> UIText ("  - " <> t)) history
      -- On Air visualizer (candy): classic segmented spectrum analyzer. Each band is
      -- a stack of blocks rising green -> yellow -> red; a dim "track" of unlit blocks
      -- sits behind so the full range reads even when quiet. Drawn in a child region so
      -- the draw-list rects anchor to it. Level fed live from the audio worker FFT.
      -- (yeuph 2026-06-21)
      nbViz    = length spectrum
      -- Responsive width (yeuph): scale to the panel's live content width, capped at
      -- 544. Below the cap the bars fill the window (equal WindowPadding margins);
      -- above it they hold 544 and the right gap grows. 1-frame lag is imperceptible.
      vizMaxW  = 544 :: Float
      vizW     = if onAirW <= 1 then vizMaxW else min vizMaxW onAirW
      vizH     = 120 :: Float                    -- 25% taller (yeuph)
      vizGap   = 2 :: Float
      vizStep  = if nbViz > 0 then vizW / fromIntegral nbViz else vizW
      vizBarW  = max 2 (vizStep - vizGap)
      segH     = 6 :: Float
      segStep  = 8 :: Float                       -- segH + 2px gap
      nSeg     = max 1 (floor (vizH / segStep) :: Int)
      hsv2rgb h s v =
        let i = floor (h * 6) :: Int
            f = h * 6 - fromIntegral i
            p = v * (1 - s); q = v * (1 - s * f); t = v * (1 - s * (1 - f))
        in case i `mod` 6 of
             0 -> (v, t, p); 1 -> (q, v, p); 2 -> (p, v, t)
             3 -> (p, q, v); 4 -> (t, p, v); _ -> (v, p, q)
      -- segment colour by HEIGHT: green (bottom) -> yellow -> red (top)
      segColor j = hsv2rgb (0.33 * (1 - fromIntegral j / fromIntegral (max 1 (nSeg - 1)))) 0.9 1.0
      vizBars = concat
        [ let lvl = max 0 (min 1 (spectrum !! i))
              lit = round (lvl * fromIntegral nSeg) :: Int
              bx  = fromIntegral i * vizStep
          in [ let sy = vizH - fromIntegral (j + 1) * segStep
                   (r, g, b) = segColor j
                   -- lit blocks full colour; unlit blocks a neutral gray track (yeuph)
                   (r', g', b') = if j < lit then (r, g, b) else (0.17, 0.17, 0.20)
               in DrawRectFilled bx sy vizBarW segH r' g' b'
             | j <- [0 .. nSeg - 1] ]
        | i <- [0 .. nbViz - 1] ]
      vizCmds = [ BeginChild "##djviz" vizW vizH True ] ++ vizBars ++ [ EndChild ]
  return $ [ Kit KitBroadcastWindowSize 0 "" djScale (pcWinWidth ctx) (pcWinHeight ctx)
           , PanelSpec.panelWindowCommand "DJ"
           , TabBarBegin 9480 "##dj_tabs"
           -- "Listener" — the default tab (first tab = default; selected stays False so
           -- ImGui owns click-switching, else SetSelected re-pins it every frame)
           , TabItem 9481 "Listener" False
           , ColorText "NOW PLAYING" 0.5 0.75 1.0
           , ColorText ("   " <> npText) 1.0 1.0 0.85   -- title on its own line, bright
           ] ++ vizCmds ++
           [ Separator
           , ColorText "STATION" 0.6 0.8 0.7
           , SameLine
           , UIText ("  " <> stationText)
           ] ++ (if T.null detailText then [] else [ UIText ("   " <> detailText) ])
           ++ [ sourceLine
           , Checkbox 23055 "Announce track changes in local chat" chatNotify
           , Tooltip "Prints a '\9834 Artist - Track' line in nearby chat when the stream's track changes. Local only - nobody else sees it."
           ] ++ announceRow ++ [Separator] ++ listenerLine ++
           [ Separator
           , ColorText "RECENTLY PLAYED" 0.6 0.7 0.9
           ] ++ historyCmds ++
           [ TabItemEnd
           -- "DJ" — controls for the broadcaster
           , TabItem 9482 "DJ" forceDJ
           ] ++ broadcastCommands ++
           [ TabItemEnd
           , TabBarEnd
           , EndWindow
           ]

-- | The Help window (Help > Controls, Help > Chat commands, F1, /help): tab Controls = the
-- controls card ('controlsCardCmds'), tab Chat commands = the command reference. A menu item or
-- F1 asks for its tab once through gsHelpTabRequest; otherwise the last tab stays. Esc closes it.
renderCommandsDialog :: GUIState -> IO [UICmd]
renderCommandsDialog gs = do
  open <- readIORef (gsCommandsOpen gs)
  if not open then return []
  else do
   tabReq <- atomicModifyIORef' (gsHelpTabRequest gs) (\r -> (Nothing, r))
   return $
    [ SetWindowPos 300 50
    , SetWindowSize 760 680
    , PanelSpec.panelWindowCommand "Commands"
    , TabBarBegin 7406 "##help_tabs"
    , TabItem 7407 "Controls" (tabReq == Just 0)
    ] ++ controlsCardCmds ++
    [ TabItemEnd
    , TabItem 7408 "Chat commands" (tabReq == Just 1)
    , ColorText "Chat Commands" 0.9 0.7 0.3
    , Separator
    , BeginChild "##cmd_list" 0 (-30) False
    , TableBegin 0 "##cmd_tbl" 2
    , TableNextCol, ColorText "Command" 0.6 0.6 0.6
    , TableNextCol, ColorText "Action" 0.6 0.6 0.6
    , TableNextCol, UIText "/tp home"
    , TableNextCol, UIText "Teleport home"
    , TableNextCol, UIText "/tp x y z"
    , TableNextCol, UIText "Teleport to coordinates"
    , TableNextCol, UIText "/tp link"
    , TableNextCol, UIText "Teleport to a place link"
    , TableNextCol, UIText "/sit"
    , TableNextCol, UIText "Sit on selected object"
    , TableNextCol, UIText "/stand"
    , TableNextCol, UIText "Stand up"
    , TableNextCol, UIText "/fly"
    , TableNextCol, UIText "Toggle flight"
    , TableNextCol, UIText "/pay N"
    , TableNextCol, UIText "Open Pay for the selected, L$N filled in"
    , TableNextCol, UIText "/profile name"
    , TableNextCol, UIText "View avatar profile"
    , TableNextCol, UIText "/mute name"
    , TableNextCol, UIText "Mute avatar"
    , TableNextCol, UIText "/unmute name"
    , TableNextCol, UIText "Unmute avatar"
    , TableNextCol, UIText "/tpoffer name"
    , TableNextCol, UIText "Offer teleport"
    , TableNextCol, UIText "/offerfriend name"
    , TableNextCol, UIText "Offer friendship"
    , TableNextCol, UIText "/shout msg"
    , TableNextCol, UIText "Shout (30m range)"
    , TableNextCol, UIText "/whisper msg"
    , TableNextCol, UIText "Whisper (10m range)"
    , TableNextCol, UIText "/me action"
    , TableNextCol, UIText "Emote action"
    , TableNextCol, UIText "/N message"
    , TableNextCol, UIText "Send on channel N"
    , TableNextCol, UIText "//message"
    , TableNextCol, UIText "Send on the channel used last"
    , TableNextCol, UIText "/events"
    , TableNextCol, UIText "Open event search"
    , TableNextCol, UIText "/landmark name"
    , TableNextCol, UIText "Save current location"
    , TableNextCol, UIText "/landmarks"
    , TableNextCol, UIText "Open landmarks panel"
    , TableNextCol, UIText "/pos"
    , TableNextCol, UIText "Show current position"
    , TableNextCol, UIText "/dd N"
    , TableNextCol, UIText "Set draw distance (16-512m)"
    , TableNextCol, UIText "/clear"
    , TableNextCol, UIText "Clear chat history"
    , TableNextCol, UIText "/online"
    , TableNextCol, UIText "List online friends"
    , TableNextCol, UIText "/help"
    , TableNextCol, UIText "Show command list"
    , TableNextCol, ColorText "-- Navigation --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/home"
    , TableNextCol, UIText "Teleport home"
    , TableNextCol, UIText "/sethome"
    , TableNextCol, UIText "Set home to current pos"
    , TableNextCol, UIText "/groundsit"
    , TableNextCol, UIText "Sit on ground"
    , TableNextCol, UIText "/map [region]"
    , TableNextCol, UIText "Open world map"
    , TableNextCol, UIText "/slurl"
    , TableNextCol, UIText "Generate SLURL for current pos"
    , TableNextCol, UIText "/back"
    , TableNextCol, UIText "Return to previous location"
    , TableNextCol, UIText "/goto name"
    , TableNextCol, UIText "TP to saved landmark"
    , TableNextCol, UIText "/lm name"
    , TableNextCol, UIText "Save landmark (shorthand)"
    , TableNextCol, UIText "/fav name"
    , TableNextCol, UIText "Pin to favorites bar"
    , TableNextCol, UIText "/unfav name"
    , TableNextCol, UIText "Remove from favorites"
    , TableNextCol, UIText "/favs"
    , TableNextCol, UIText "List pinned favorites"
    , TableNextCol, UIText "/rename old = new"
    , TableNextCol, UIText "Rename a landmark"
    , TableNextCol, UIText "/vol 0-100"
    , TableNextCol, UIText "Set music volume"
    , TableNextCol, UIText "/music"
    , TableNextCol, UIText "Music info + player panel"
    , TableNextCol, UIText "/scan"
    , TableNextCol, UIText "Radar summary by distance"
    , TableNextCol, UIText "/tphistory"
    , TableNextCol, UIText "Show teleport history"
    , TableNextCol, ColorText "-- Social --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/busy"
    , TableNextCol, UIText "Toggle busy mode"
    , TableNextCol, UIText "/re [msg]"
    , TableNextCol, UIText "Reply to last IM"
    , TableNextCol, UIText "/note name text"
    , TableNextCol, UIText "Set note on avatar"
    , TableNextCol, UIText "/viewnote name"
    , TableNextCol, UIText "View avatar note"
    , TableNextCol, UIText "/notes"
    , TableNextCol, UIText "List all notes"
    , TableNextCol, UIText "/avatar name"
    , TableNextCol, UIText "Quick avatar info"
    , TableNextCol, UIText "/watch name"
    , TableNextCol, UIText "Add to watchlist"
    , TableNextCol, UIText "/unwatch name"
    , TableNextCol, UIText "Remove from watchlist"
    , TableNextCol, UIText "/watchlist"
    , TableNextCol, UIText "Show watchlist"
    , TableNextCol, UIText "/find [query]"
    , TableNextCol, UIText "Universal search"
    , TableNextCol, ColorText "-- Camera --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/look name"
    , TableNextCol, UIText "Focus camera on avatar"
    , TableNextCol, UIText "/savecam name"
    , TableNextCol, UIText "Save camera position"
    , TableNextCol, UIText "/loadcam name"
    , TableNextCol, UIText "Restore camera position"
    , TableNextCol, UIText "/listcam"
    , TableNextCol, UIText "List saved camera presets"
    , TableNextCol, ColorText "-- Info --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/siminfo"
    , TableNextCol, UIText "Sim performance stats"
    , TableNextCol, UIText "/parcelinfo"
    , TableNextCol, UIText "Parcel details"
    , TableNextCol, UIText "/music"
    , TableNextCol, UIText "Parcel music URL"
    , TableNextCol, UIText "/whoami"
    , TableNextCol, UIText "Your status info"
    , TableNextCol, UIText "/uptime"
    , TableNextCol, UIText "Session duration"
    , TableNextCol, UIText "/region"
    , TableNextCol, UIText "Region info + SLURL"
    , TableNextCol, UIText "/inspect"
    , TableNextCol, UIText "Show selected object details"
    , TableNextCol, UIText "/perms"
    , TableNextCol, UIText "Show object permissions"
    , TableNextCol, UIText "/copyuuid"
    , TableNextCol, UIText "Copy object UUID to chat"
    , TableNextCol, ColorText "-- Estate --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/eject name"
    , TableNextCol, UIText "Eject from estate"
    , TableNextCol, UIText "/estban name"
    , TableNextCol, UIText "Ban from estate"
    , TableNextCol, UIText "/freeze name"
    , TableNextCol, UIText "Freeze avatar"
    , TableNextCol, UIText "/unfreeze name"
    , TableNextCol, UIText "Unfreeze avatar"
    , TableNextCol, UIText "/return"
    , TableNextCol, UIText "Return selected object"
    , TableNextCol, ColorText "-- Export --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/savechat"
    , TableNextCol, UIText "Save chat to file"
    , TableNextCol, UIText "/saveims"
    , TableNextCol, UIText "Save all IMs to files"
    , TableNextCol, UIText "/exportnearby"
    , TableNextCol, UIText "Export nearby list"
    , TableNextCol, UIText "/chatlog"
    , TableNextCol, UIText "Toggle auto chat logging"
    , TableNextCol, UIText "/clearchat"
    , TableNextCol, UIText "Clear chat history"
    , TableNextCol, UIText "/render"
    , TableNextCol, UIText "Clear derender list"
    , TableNextCol, UIText "/outfits"
    , TableNextCol, UIText "Open outfits panel"
    , TableNextCol, UIText "/worn"
    , TableNextCol, UIText "Open currently worn panel"
    , TableNextCol, UIText "/help"
    , TableNextCol, UIText "Show this commands reference"
    , TableNextCol, UIText "/clearim"
    , TableNextCol, UIText "Clear all IM conversations"
    , TableNextCol, UIText "/closeall"
    , TableNextCol, UIText "Close all panels"
    , TableNextCol, UIText "/nearby"
    , TableNextCol, UIText "Open nearby panel"
    , TableNextCol, UIText "/minimap"
    , TableNextCol, UIText "Open minimap"
    , TableNextCol, UIText "/areasearch"
    , TableNextCol, UIText "Open area search"
    , TableNextCol, UIText "/events"
    , TableNextCol, UIText "Open event search"
    , TableNextCol, UIText "/nearbysort"
    , TableNextCol, UIText "Toggle nearby sort (distance/name)"
    , TableNextCol, ColorText "-- Animation --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/anim <uuid>"
    , TableNextCol, UIText "Play animation by UUID"
    , TableNextCol, UIText "/stopanim [uuid]"
    , TableNextCol, UIText "Stop animation (or stop all)"
    , TableNextCol, ColorText "-- Appearance --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/hover <-2..2>"
    , TableNextCol, UIText "Set avatar hover height"
    , TableNextCol, UIText "/copy <text>"
    , TableNextCol, UIText "Copy text to clipboard"
    , TableNextCol, UIText "/tphere name"
    , TableNextCol, UIText "Offer teleport (alias)"
    , TableNextCol, ColorText "-- Docking --" 0.9 0.7 0.3
    , TableNextCol, UIText ""
    , TableNextCol, UIText "/dock panel slot"
    , TableNextCol, UIText "Dock to corner (tl/tr/bl/br)"
    , TableNextCol, UIText "/undock panel"
    , TableNextCol, UIText "Undock panel"
    , TableNextCol, UIText "/undockall"
    , TableNextCol, UIText "Undock all panels"
    , TableNextCol, UIText "/docks"
    , TableNextCol, UIText "List docked panels"
    , TableNextCol, UIText "/dockwidth slot px"
    , TableNextCol, UIText "Override slot width"
    , TableNextCol, UIText "/swap slot1 slot2"
    , TableNextCol, UIText "Swap two dock slots"
    , TableNextCol, UIText "/layout save name"
    , TableNextCol, UIText "Save dock+panels preset"
    , TableNextCol, UIText "/layout load name"
    , TableNextCol, UIText "Restore layout preset"
    , TableNextCol, UIText "/layout list"
    , TableNextCol, UIText "List saved layouts"
    , TableNextCol, UIText "/layout delete name"
    , TableNextCol, UIText "Delete layout preset"
    , TableNextCol, UIText "/dockmanager"
    , TableNextCol, UIText "Open dock manager"
    , TableNextCol, UIText "/emoji"
    , TableNextCol, UIText "Open emoji picker"
    , TableNextCol, UIText "/actions"
    , TableNextCol, UIText "Toggle Quick Actions panel"
    , TableNextCol, UIText "/copyurl"
    , TableNextCol, UIText "Copy last URL from chat/IMs"
    , TableNextCol, UIText "/markread"
    , TableNextCol, UIText "Mark all IMs as read"
    , TableNextCol, UIText "/overlay"
    , TableNextCol, UIText "Toggle chat overlay bar"
    , TableNextCol, UIText "/chatbar"
    , TableNextCol, UIText "Toggle chat overlay (alias)"
    , TableNextCol, UIText "/scrolllock"
    , TableNextCol, UIText "Toggle chat scroll lock"
    , TableNextCol, UIText "/session"
    , TableNextCol, UIText "Show session summary stats"
    , TableNextCol, UIText "/exportprefs"
    , TableNextCol, UIText "Export preferences to backup"
    , TableNextCol, UIText "/importprefs"
    , TableNextCol, UIText "Import preferences from backup"
    , TableEnd
    , EndChild
    , TabItemEnd
    , TabBarEnd
    , Separator
    , Button 7404 "Close"
    , EndWindow
    ]

-- | The Controls tab of the Help window: the owner-approved controls card (lane-ALPHA card v4,
-- 3DD3234B: v2 + the G = Get up row that landed), as text rows. One deviation, flagged to Envy:
-- the card's "Ctrl+Q, Alt+F4: quit, OpenGirl asks first (so does the X)" is not what the build
-- does (no Ctrl+Q; Alt+F4 and the X quit at once), so that row says what is true.
controlsCardCmds :: [UICmd]
controlsCardCmds =
  [ ColorText "Everything your keys and mouse do. Press F1 any time to see this again." 0.6 0.6 0.6
  , BeginChild "##controls_card" 0 (-34) False
  ] ++ concatMap section
  [ ("MOVING",
      [ ("W / S", "walk forward / back"), ("A / D", "turn left / right")
      , ("Arrow keys", "the same as W / S / A / D"), ("Q / E", "step sideways")
      , ("W twice, hold", "run while you hold it")
      , ("Shift+W or W three times", "autorun, hands free (W or S stops)")
      , ("F or Home", "fly on / off"), ("G", "get up: stand, stop animations")
      , ("Space / Shift", "up / down while flying"), ("Page Up / Down", "fly up / down")
      , ("C", "down (crouch; fly down)"), ("Hold Page Up", "take off") ])
  , ("LEAVING",
      [ ("Esc", "menu on / off (Log Out is in it)")
      , ("Esc twice, fast", "asks to log out")
      , ("Esc or Enter there", "log out and quit")
      , ("Alt+F4, the window X", "quit") ])
  , ("HELP",
      [ ("F1", "this card (also Help > Controls)")
      , ("Shift+F1", "engine numbers overlay (for testers)") ])
  , ("CAMERA",
      [ ("Right-drag", "swing the camera around you"), ("Alt + left-drag", "the same swing")
      , ("Middle-drag", "camera pan"), ("Wheel", "zoom in / out")
      , ("Double-click, Alt + click", "set camera orbit (it follows)")
      , ("F2", "first-person view on / off"), ("F3", "camera back behind you")
      , ("F4", "mouselook on / off (Esc leaves)"), ("F5", "lock the camera where it is") ])
  , ("PICTURES",
      [ ("F6", "face close-up, no UI (F3 goes back)"), ("F7", "full body, no UI (F3 goes back)")
      , ("F10", "look up at the sky, no UI (F3 goes back)"), ("F11", "save a screenshot")
      , ("F8", "object names on / off"), ("F9", "hide / show HUDs") ])
  , ("MOUSE ON THINGS",
      [ ("Left-click", "touch it: doors, buttons, vendors")
      , ("Right-click", "menu for it, with Touch and Sit")
      , ("Ctrl + double-click", "an avatar: send them an IM")
      , ("Click a HUD", "touch the HUD"), ("Drag a HUD", "move it (it stays there)")
      , ("Double-click a map", "teleport there"), ("Wheel on world map", "zoom the map") ])
  , ("CHAT",
      [ ("Enter", "send what you typed in chat")
      , ("Ctrl+Enter", "new line in the big chat box")
      , ("/help", "list of chat commands") ])
  , ("WINDOWS  (Ctrl + key, when you are not typing)",
      [ ("H", "Chat"), ("T", "Messages"), ("I", "Inventory"), ("M", "Minimap"), ("G", "Groups")
      , ("N", "Nearby"), ("L", "Landmarks"), ("F", "Search"), ("B", "Area search"), ("O", "Events")
      , ("J", "Console"), ("K", "Network"), ("P", "Preferences"), ("U", "Music"), ("E", "Ellie")
      , ("W", "close the front window") ])
  ] ++
  [ Spacer 8
  , ColorText "Coming from another viewer?" 0.9 0.7 0.3
  , Separator
  ] ++ map (\s -> UIText ("\8226 " <> s))
  [ "Esc twice, fast, asks to log out; Esc or Enter there quits OpenGirl. To reset the camera, press F3."
  , "M is not mouselook here: press F4."
  , "Ctrl+R opens Preferences. Autorun is also Shift+W."
  , "Ctrl+M opens the minimap. Ctrl+G opens Groups."
  , "No camera keys: right-drag swings, middle-drag pans."
  ] ++
  [ EndChild ]
  where
    section (title, rows) =
      [ Spacer 6, ColorText title 0.9 0.7 0.3, Separator
      , TableBegin 0 ("##card_" <> title) 2 ]
      ++ concat [ [TableNextCol, UIText k, TableNextCol, UIText v] | (k, v) <- rows ]
      ++ [ TableEnd ]

-- | Universal search panel: searches across friends, nearby, groups, landmarks, chat.
-- Searches local data only — no protocol messages needed.
renderUniversalSearch :: GUIState -> IO [UICmd]
renderUniversalSearch gs = do
  query <- readIORef (gsUniversalSearch gs)
  if T.null query
    then return $ [ SetWindowSize 420 300
                  , PanelSpec.panelWindowCommand "QuickSearch"
                  , ColorText "Search friends, nearby, groups, landmarks:" 0.5 0.5 0.5
                  , filterBoxCmd 22000
                  , EndWindow ]
    else do
      friends <- readIORef (gsFriends gs)
      avatars <- readIORef (gsNearby gs)
      groups <- readIORef (gsGroups gs)
      landmarks <- slmRows <$> readIORef (gsServerLandmarks gs)
      sessions <- readIORef (gsIMSessions gs)
      let needle = T.toLower query
          -- Search friends
          friendMatches = take 5 [ (k, fi) | (k, fi) <- Map.toList friends
                                 , T.isInfixOf needle (T.toLower (fiName fi)) ]
          friendCmds = if null friendMatches then []
                       else [ColorText "Friends" 0.4 0.8 0.4, Separator]
                         ++ concatMap (\(idx, (_, fi)) ->
                            let onColor = if fiOnline fi then (0.2, 1.0, 0.2) else (0.5, 0.5, 0.5)
                                (oR, oG, oB) = onColor
                                status = if fiOnline fi then " (online)" else ""
                            in [ Button (22100 + fromIntegral idx) (fiName fi <> "##qs_f" <> T.pack (show idx))
                               , SameLine, ColorText status oR oG oB ]
                           ) (zip [0::Int ..] friendMatches)
          -- Search nearby
          nearMatches = take 5 [ av | av <- avatars
                               , T.isInfixOf needle (T.toLower (naName av)) ]
          nearbyCmds = if null nearMatches then []
                       else [Separator, ColorText "Nearby" 0.4 0.6 1.0, Separator]
                         ++ concatMap (\(idx, av) ->
                            [ Button (22200 + fromIntegral idx) (naName av <> "##qs_n" <> T.pack (show idx)) ]
                           ) (zip [0::Int ..] nearMatches)
          -- Search groups
          groupMatches = take 5 [ gi | gi <- groups
                                , T.isInfixOf needle (T.toLower (T.pack (giName gi))) ]
          groupCmds = if null groupMatches then []
                      else [Separator, ColorText "Groups" 0.8 0.6 0.4, Separator]
                        ++ concatMap (\(idx, gi) ->
                           [ Button (22300 + fromIntegral idx) (T.pack (giName gi) <> "##qs_g" <> T.pack (show idx)) ]
                          ) (zip [0::Int ..] groupMatches)
          -- Search landmarks (the account's Landmarks folder; same filter as the click handler)
          lmMatches = take 5 (filter (serverLandmarkMatches query) landmarks)
          lmCmds = if null lmMatches then []
                   else [Separator, ColorText "Landmarks" 0.8 0.8 0.4, Separator]
                     ++ concatMap (\(idx, lm) ->
                        [ Button (22400 + fromIntegral idx) (slName lm <> "##qs_l" <> T.pack (show idx)) ]
                        ++ (if T.null (slDesc lm) then []
                            else [SameLine, ColorText (" " <> slDesc lm) 0.4 0.4 0.4])
                       ) (zip [0::Int ..] lmMatches)
          -- Search IM conversations
          imMatches = take 3 [ sess | (_, sess) <- Map.toList sessions
                             , T.isInfixOf needle (T.toLower (isPartnerName sess)) ]
          imCmds = if null imMatches then []
                   else [Separator, ColorText "Conversations" 0.6 0.4 0.8, Separator]
                     ++ concatMap (\(idx, sess) ->
                        let unread = isUnread sess
                            badge = if unread > 0 then " (" <> T.pack (show unread) <> " unread)" else ""
                        in [ Button (22500 + fromIntegral idx) (isPartnerName sess <> badge <> "##qs_i" <> T.pack (show idx)) ]
                       ) (zip [0::Int ..] imMatches)
          totalResults = length friendMatches + length nearMatches + length groupMatches
                       + length lmMatches + length imMatches
          noResults = rowsOrNoMatches query (totalResults == 0) []   -- [INVSEARCH] F3 (was "No results found")
      return $ [ SetWindowSize 420 0
               , PanelSpec.panelWindowCommand "QuickSearch"
               , filterBoxCmd 22000
               , SameLine, ColorText (T.pack $ show totalResults <> " results") 0.5 0.5 0.5
               , BeginChild "##qs_scroll" 0 300 False
               ] ++ friendCmds ++ nearbyCmds ++ groupCmds ++ lmCmds ++ imCmds ++ noResults
               ++ [ EndChild, EndWindow ]

-- | Favorites bar: pinned landmarks for quick teleport. Shown above bottom toolbar.
-- Button IDs: 24000-24099 (TP), 24100-24199 (remove)
renderFavoritesBar :: GUIState -> PanelContext -> IO [UICmd]
renderFavoritesBar gs ctx = do
  favs <- readIORef (gsFavorites gs)
  if null favs then return []
  else do
    let wW = pcWinWidth ctx
        wH = pcWinHeight ctx
        barH = 28 * panelGeometryScale
        favBtns = concatMap (\(idx, lm) ->
          let btnId = 24000 + fromIntegral idx :: Word32
              rmId  = 24100 + fromIntegral idx :: Word32
              locStr = lmRegion lm <> " (" <> T.pack (show (round (lmX lm) :: Int))
                     <> ", " <> T.pack (show (round (lmY lm) :: Int))
                     <> ", " <> T.pack (show (round (lmZ lm) :: Int)) <> ")"
          in [ Button btnId (lmName lm <> "##fav" <> T.pack (show idx))
             , Tooltip ("Teleport to " <> locStr)
             , SameLine ]
          ) (zip [0 :: Int ..] (take 10 favs))
    return $ [ SetWindowPosAlways 0 (wH - barH - 58 * panelGeometryScale)
             , SetWindowSizeAlways wW barH
             , PanelSpec.panelWindowCommand "FavoritesBar"
             , ColorText "Fav:" 0.5 0.5 0.5
             , SameLine
             ] ++ favBtns ++ [EndWindow]

-- | Bottom toolbar with quick-access panel buttons (like Firestorm's button bar).
-- Shows live badges: IM unread count, friends online count, nearby count.
renderBottomBar :: GUIState -> Map.Map Text Bool -> PanelContext -> IO [UICmd]
renderBottomBar gs panels ctx = do
  uiScale <- (1.5 *) <$> readIORef (gsUiScale gs)
  -- Read badge counts
  imSessions <- readIORef (gsIMSessions gs)
  friends <- readIORef (gsFriends gs)
  nearby <- readIORef (gsNearby gs)
  chatNews <- readIORef (gsChatUnread gs)
  chatOvl <- readIORef (gsChatOverlay gs)
  uiTheme <- readIORef (gsUiTheme gs)
  let -- Owner 09-27: the unread badge was a fixed blue that clashed with GothGirl. Use each theme's
      -- own "selected" colour (the same ones the Preferences UI Theme buttons use).
      (hlR, hlG, hlB) = case uiTheme of
        0 -> (0.86, 0.31, 0.59)   -- CaliGirl pink
        1 -> (0.74, 0.50, 0.27)   -- CottageGirl honey (0.42 counts as red = danger in UiPick::Red)
        _ -> (0.90, 0.70, 0.30)   -- GothGirl accent
  let isOpen "ChatOverlay" = chatOvl
      isOpen name = Map.findWithDefault False name panels
      wW = pcWinWidth ctx
      wH = pcWinHeight ctx
      -- Toolbar height; the engine centers the measured text/button row in it.
      -- Integral pixels +
      -- 1px bottom overscan below: 23*1.5 = 34.5px placed at fractional coords
      -- left a visible seam under the bar (yeuph 2026-07-03 "few pixels gap").
      barH = stripHeight 23 uiScale
      -- Badge counts
      imUnread = sum [isUnread s | s <- Map.elems imSessions]
      groupUnread = sum [isUnread s | s <- Map.elems imSessions, isGroup s]
      friendsOnline = length [() | fi <- Map.elems friends, fiOnline fi]
      nearbyCount = length nearby
      -- Format badge text
      badged label cnt
        | cnt > 0   = label <> "(" <> T.pack (show cnt) <> ")"
        | otherwise  = label
      -- [CHAT-NEWS] The number only, no colour: in a club the button would glow all evening (GUI-5 below).  Two digits
      -- at most, or the whole bar moves with every line.
      -- "###": the button keeps one name while its words change, or a line between press and release loses the click.
      chatNewsLabel | chatNews > 99 = "Chat(99+)###tbchat"
                    | otherwise = badged "Chat" chatNews <> "###tbchat"
      -- Button IDs 7020-7055 for toolbar (essential quick-access only)
      btns = [ (7020, chatNewsLabel, "Chat",     0 :: Int)
             , (7023, badged "IMs" imUnread,     "IM",      imUnread)
             , (7021, badged "Friends" friendsOnline, "Friends", friendsOnline)
             -- Nearby removed from the toolbar (yeuph 2026-06-21): the avatar count is
             -- already in the top status bar (no need to see it twice, and it re-flickered
             -- as avatars came/went). Nearby is toggled from the Panels panel checkbox.
             , (7024, badged "Groups" groupUnread,  "Groups",  groupUnread)
             , (7025, "Inventory",  "Inventory",   0)
             , (7026, "Minimap",    "Minimap",     0)
             , (7037, "World Map",  "WorldMap",    0)
             , (7055, "Search",     "Search",      0)
             , (7034, "Landmarks",  "Landmarks",   0)
             , (7056, "Build",      "BuildTools",  0)
             , (7038, "Prefs",      "Preferences", 0)
             -- GUI-6 (2026-09-20, dC): the owner asked for a Panels button on the bottom
             -- bar.  "Panels" is chrome (no manifest toggle id), so the id is literal and
             -- the handler below routes it to the same guiTogglePanel the menu item uses.
             , (7057, "Panels",     "Panels",      0)
             ]
      renderBtn (bid, label, name, cnt) =
        -- Owner 12-05 (voice): no more [Brackets] for an open panel. The label stays as it is and the
        -- engine draws a QUIET "on" state for ButtonToolbar: a slightly tinted fill + a thin accent
        -- underline (renderer_c_api.cpp UI_BUTTON mode 5). The engine also centres the whole row.
        let lbl = label
            -- GUI-5 (2026-09-20): THE FRIENDS BUTTON MUST NOT STAY BLUE. `friendsOnline > 0` is a
            -- durable state, so the old `cnt > 0` highlight painted it blue essentially always; the
            -- blue is meant for a transient "something to look at" badge. The COUNT is in the label
            -- (`badged "Friends" friendsOnline`), so the information stays without the colour.
            btn = if name /= "Friends" && cnt > 0 && not (isOpen name)
                  then ColorButton bid lbl hlR hlG hlB  -- transient badge highlight (unread), theme colour
                  else ButtonToolbar bid lbl (isOpen name)
            -- G5 (12-13 audit leg): "<name> panel" only repeated the button's own label, and on a bar
            -- at the screen's bottom edge that tooltip sat over the NEXT button's label ("WorldMap
            -- panel" hid "Search"). Only a tooltip that says something the label does not is kept.
            tips | bid == 7024 && cnt > 0 = [Tooltip "Open the unread group chat (right-click: ignore)"]
                 | otherwise              = []
        in [btn] ++ tips ++ [SameLine]
  collapsed <- readIORef (gsToolbarCollapsed gs)
  -- G2c (owner 12-13, his DMs 15:20:27Z-15:20:54Z: the bottom BAR is "semi-hideable ... leaves a little
  -- tab ... that can be clicked that puts it back and has a hide button"; "the panels would change
  -- position with it ofc"). Hidden = the SAME ##toolbar window shrunk to a thin strip holding one small
  -- "Show bar" button; the engine measures the window, so the dock reserve follows it and bottom-docked
  -- panels drop into the freed space (and the world rect / view centre with them, G2). PIN_RENDER.
  if collapsed
    then do
      let tabH = toolbarTabHeight uiScale
      -- LEG 2 nit (12-13): the engine drew the tab's plate at the FULL bar row height (~34 px at 1.5x)
      -- inside this ~21 px strip, so its label was cut by the screen edge. The engine now caps the row
      -- at the window's visible height (renderer_c_api.cpp, ##toolbar Begin), and the strip
      -- ('toolbarTabHeight') is sized from the tab's font ('toolbarTabFont'), so the label fits.
      return [ SetWindowPosAlways 0 (wH - tabH)
             , SetWindowSizeAlways wW (tabH + 1)
             , PanelSpec.panelWindowCommand "Toolbar"
             , PushFont (toolbarTabFont uiScale) False
             , ButtonToolbar toolbarShowId "Show bar" False
             , Tooltip "Show the bottom bar"
             , PopFont
             , EndWindow ]
    else
      return $ [ SetWindowPosAlways 0 (wH - barH)
         , SetWindowSizeAlways wW (barH + 1)  -- 1px overscan past the screen edge: no seam under the bar
         , PanelSpec.panelWindowCommand "Toolbar"
         ] ++ concatMap renderBtn btns
         ++ [ ButtonToolbar toolbarHideId "Hide" False
            , Tooltip "Hide the bar (a small tab at the bottom brings it back)" ]
         ++ [EndWindow]

-- | G2c: the bottom bar's hide button and its restore tab (free ids in the 7000-7099 bar band).
toolbarHideId, toolbarShowId :: Word32
toolbarHideId = 7061
toolbarShowId = 7062

{-# INLINE toolbarTabHeight #-}
-- | G2c: the collapsed bar's strip height (whole px, like 'stripHeight'): ~70 % of the bar, enough for
-- the "Show bar" tab; this is also the dock reserve while the bar is hidden. Sized from
-- 'toolbarTabFont': the toolbar window scales its font by 1.30 (engine), so the label's line is
-- 13 x s px at most and the strip (16 x s), which the tab's plate now fills exactly, holds it.
toolbarTabHeight :: Float -> Float
toolbarTabHeight = stripHeight 16

{-# INLINE toolbarTabFont #-}
-- | G2c: the "Show bar" tab's font size in px (before the toolbar's 1.30 window font scale).
toolbarTabFont :: Float -> Float
toolbarTabFont uiScale = 10 * uiScale

-- | Owner 12-17: the people count beside a landmark reads GREEN, and a 0 reads RED. Drawn with
-- 'ColorTextAtomicExact', because the engine's theme text remap (UiPick::TextColor) turns any green
-- into off-white (GothGirl) or blue / brown ink (CaliGirl / CottageGirl). One shade per theme
-- (0 CaliGirl, 1 CottageGirl, 2 GothGirl; any other value clamps to 0..2 like the engine's Apply),
-- each >= 4.5:1 (WCAG) on that theme's panel body. GothGirl keeps the old Friends "Online (N)" green
-- (0.2 1.0 0.2); that green reads 1.2:1 on the light themes, so they get a darker one. Pure; the gate
-- checks every theme x {0, n} pair's contrast.
landmarkPeopleColor :: Int -> Int -> (Float, Float, Float)
landmarkPeopleColor theme n = case (max 0 (min 2 theme), n == 0) of
  (0, False) -> rgb 0x0E 0x6B 0x26
  (0, True)  -> rgb 0xB3 0x00 0x1B
  (1, False) -> rgb 0x05 0x3F 0x12
  (1, True)  -> rgb 0x70 0x0A 0x10
  (_, False) -> (0.2, 1.0, 0.2)
  (_, True)  -> (1.0, 0.33, 0.33)
  where rgb r g b = (r / 255, g / 255, b / 255)
{-# INLINE landmarkPeopleColor #-}

-- | Landmarks panel (Landmarks C1, 2026-11-04): the ACCOUNT's Landmarks folder (from the
-- inventory tree; a click SELECTS, Teleport goes by the landmark's asset), a collapsed read-only "Old
-- local bookmarks" section when the old dev-box file exists, and the teleport history.
-- Owner 2026-12-17: every row reads `name [people]  Teleport  Rename  Remove`. The people count is
-- the landmark population loop's cached map (Viewer.CallbackWiring, keyed by the landmark's asset id).
-- PIN class: PIN_RENDER. Reads memory only (one IORef read of that map; no network, no new thread);
-- the folder fetch is handleInventoryEvents' job, the asset reads and counts are the loop's.
renderLandmarks :: GUIState -> PanelContext -> IO [UICmd]
renderLandmarks gs ctx = do
  server <- readIORef (gsServerLandmarks gs)
  lmPops <- readIORef (wmsLandmarkPopulations (gsWorldMap gs))
  uiTheme <- readIORef (gsUiTheme gs)  -- the people count's shade (landmarkPeopleColor)
  oldBookmarks <- readIORef (gsOldLocalBookmarks gs)
  oldOpen <- readIORef (gsOldBookmarksOpen gs)
  undoEntry <- readIORef (gsLandmarkUndo gs)
  -- c4: a row removed to Trash hides at the click for landmarkHideSecs (gsLandmarkHidden, PIN_RENDER).
  lmHidden <- readIORef (gsLandmarkHidden gs)
  nowH <- getMonotonicTime
  tpHistory <- readIORef (gsTeleportHistory gs)
  tpSearch <- readIORef (gsTPHistSearch gs)
  -- SEARCH-TP (owner 12-13): a row click SELECTS (green, "> "); only the Teleport buttons move you.
  lmPick <- readIORef (gsLandmarkPick gs)
  histPick <- readIORef (gsTPHistPick gs)
  (fetched, loading) <- case pcInventory ctx of
    Just inv -> (,) <$> readIORef (invFetched inv) <*> readIORef (invLoading inv)
    Nothing  -> pure (Set.empty, Set.empty)
  lmFilter <- T.pack <$> getInputBuf 3027  -- live: persistent ImGui buffer, filters as you type
  let rows = visibleLandmarkRows nowH lmHidden (slmRows server)
      filterActive = not (T.null (T.strip lmFilter))
      shown = take W.landmarkRowSpan (filter (serverLandmarkMatches lmFilter) rows)
      -- What the server list is doing, in words (no row is invented while it loads).
      folderPending = case slmFolder server of
        Nothing -> True
        Just f  -> any (`Set.notMember` fetched) (f : slmSubfolders server)
      folderLoading = any (`Set.member` loading) (maybe [] (: slmSubfolders server) (slmFolder server))
      status
        | folderLoading = "Loading landmarks..."
        | slmFolder server == Nothing = "Your landmarks load after login."
        | folderPending = "Landmarks not loaded yet (reopen to retry)."
        | otherwise = ""
      categories = nub (map slCategory shown)
      showHeaders = length categories > 1
      catLabel c = if T.null c then "Unfiled" else c
      -- G5 L1/L2 (12-13 audit): ONE row per landmark. Name (click = teleport) in the first column,
      -- Rename + Remove side by side in the second. They used to follow the name in the same narrow
      -- column as wrap-buttons, so one landmark's Remove dropped onto the next line beside the NEXT
      -- landmark's name. The always-empty Description column is gone: a description, when the item
      -- has one, sits under its name.
      selRow bid label key isSel
        | isSel     = [ColorButton bid ("> " <> label <> key) 0.15 0.55 0.15]
        | otherwise = [Button bid (label <> key), Tooltip "Click to select, then press Teleport"]
      -- Owner 12-17: the live population beside the landmark. A count only when one came back
      -- (never a made-up 0); "[...]" while the first count for it is on its way; else nothing.
      -- Owner 12-17 (r4): the count in green, a 0 in red, per theme; brackets kept, one item.
      popCmds lm = case Map.lookup (slAssetId lm) lmPops of
        Just p | Just n <- lmpCount p, (pr, pg, pb) <- landmarkPeopleColor uiTheme n ->
          [ SameLine, ColorTextAtomicExact ("[" <> T.pack (show n) <> "]") pr pg pb
          , Tooltip ("People in this landmark's region now: " <> T.pack (show n)
                     <> " (recounted every 5 minutes while Landmarks is open)") ]
        Just p | lmpRefreshing p ->
          [ SameLine, ColorTextAtomic "[...]" 0.45 0.75 1.0
          , Tooltip "Counting the people in this landmark's region" ]
        _ -> []
      renderRow (idx, lm) =
        [ TableNextCol ]
        ++ selRow (fromIntegral (W.landmarkRow idx)) (slName lm) ("##lm" <> T.pack (show idx))
             (lmPick == Just (PickServer (slItemId lm)))
        ++ popCmds lm
        ++ (if T.null (T.strip (slDesc lm)) then [] else [ColorText (slDesc lm) 0.5 0.5 0.5])
        ++
        [ TableNextCol
        , ButtonCompact (fromIntegral (W.landmarkRowTeleport idx)) ("Teleport##lmt" <> T.pack (show idx))
        , Tooltip ("Teleport to " <> slName lm)
        , SameLine
        , ButtonCompact (fromIntegral (W.landmarkRename idx)) ("Rename##lmr" <> T.pack (show idx))
        , SameLine
        , ButtonCompact (fromIntegral (W.landmarkRemove idx)) ("Remove##lmx" <> T.pack (show idx))
        , Tooltip "Move to Trash (Undo appears at the top)"
        ]
      indexed = zip [0 :: Int ..] shown
      rowCmds
        | filterActive || not showHeaders = concatMap renderRow indexed
        | otherwise = concatMap (\cat ->
            [ TableNextCol, ColorText (catLabel cat) 0.4 0.8 0.6, TableNextCol, UIText "" ]
            ++ concatMap renderRow [ r | r@(_, lm) <- indexed, slCategory lm == cat ]) categories
      emptyCmds
        | not (null shown) = []
        | filterActive && not (null rows) = [TableNextCol, ColorText "(no matches)" 0.4 0.4 0.4]
        | not (T.null status) = []
        | otherwise = [TableNextCol, ColorText "(no landmarks in your inventory)" 0.4 0.4 0.4]
      -- The read-only old bookmarks (Envy's call B): collapsed, never written, TP by region + position.
      oldShown = take W.oldBookmarkRowSpan
        [ lm | lm <- oldBookmarks
             , not filterActive
               || T.toCaseFold (T.strip lmFilter) `T.isInfixOf` T.toCaseFold (lmName lm <> " " <> lmRegion lm) ]
      -- G5 L3/L4 (12-13 audit): the old bookmarks are a SWITCH of the top pane, not a section stacked
      -- under the landmarks inside the same small scroll area (three scroll areas in one window, a few
      -- rows each). One list at a time gets the whole pane. No hover tooltip on the switch (it covered
      -- the list); what the list is says itself in the line beside "Back". Positions are one unbroken
      -- line ("Region (x, y, z)" used to wrap its last number onto a second line).
      oldCount = T.pack (show (length oldBookmarks))
      oldSwitchCmds
        | null oldBookmarks = []
        | oldOpen =
            [ Button (fromIntegral W.oldBookmarksToggle) "Back to your landmarks##lm_old"
            , ColorText ("Old local bookmarks (" <> oldCount <> "): read-only, on this PC only, not in your account")
                0.8 0.6 0.3 ]
        | otherwise =
            [ SameLine
            , Button (fromIntegral W.oldBookmarksToggle) ("Old local bookmarks (" <> oldCount <> ")##lm_old") ]
      oldCmds =
        [ TableBegin 0 "##lm_old_tbl" 2 ]
        ++ concatMap (\(idx, lm) ->
             [ TableNextCol ]
             ++ selRow (fromIntegral (W.oldBookmarkRow idx)) (lmName lm) ("##lmo" <> T.pack (show idx))
                  (lmPick == Just (PickOld lm)) ++
             [ TableNextCol
             , ColorTextAtomic (lmRegion lm <> " (" <> T.pack (show (round (lmX lm) :: Int))
                                <> ", " <> T.pack (show (round (lmY lm) :: Int))
                                <> ", " <> T.pack (show (round (lmZ lm) :: Int)) <> ")") 0.5 0.5 0.5
             ]) (zip [0 :: Int ..] oldShown)
        ++ [ TableEnd ]
        ++ (if null oldShown then [ColorText "(no matches)" 0.4 0.4 0.4] else [])
      -- Teleport history (most recent first, filtered)
      histList = reverse (toList tpHistory)
      tpNeedle = T.toLower tpSearch
      filteredHist = filter (\te -> T.null tpNeedle
                                 || T.isInfixOf tpNeedle (T.toLower (teRegion te)))
                     histList
      histCmds = concatMap (\(idx, te) ->
        let tpBtnId = 16300 + fromIntegral idx :: Word32
            locStr = teRegion te <> " (" <> T.pack (show (round (teX te) :: Int))
                   <> ", " <> T.pack (show (round (teY te) :: Int))
                   <> ", " <> T.pack (show (round (teZ te) :: Int)) <> ")"
        in [ TableNextCol ]
           ++ selRow tpBtnId (teRegion te) ("##tph" <> T.pack (show idx)) (histPick == Just te) ++
           [ TableNextCol, ColorText locStr 0.4 0.4 0.4
           , TableNextCol, ColorText (teTime te) 0.4 0.4 0.4
           ]
        ) (zip [0::Int ..] (tpHistoryShown tpSearch tpHistory))   -- the list a click resolves against
      -- SEARCH-TP: the selected landmark / old bookmark, and the Teleport that goes there.
      pickName = case lmPick of
        Just (PickServer itemId) -> listToMaybe [ slName r | r <- rows, slItemId r == itemId ]
        Just (PickOld lm) -> Just (lmName lm)
        Nothing -> Nothing
      pickCmds = case pickName of
        Just name -> [ SameLine, Button (fromIntegral W.landmarkTeleport) "Teleport"
                     , Tooltip ("Teleport to " <> name)
                     , SameLine, ColorText name 0.9 0.8 0.3 ]
        Nothing -> [ SameLine, ColorText "Teleport goes straight there" 0.5 0.5 0.5 ]
      histPickCmds = case histPick of
        Just te | te `elem` histList ->
          -- [TWIN-NAMES] Not the name of the landmarks' Teleport above it, or this one is dead once a landmark was used.
          [ SameLine, Button (fromIntegral W.tpHistTeleport) "Teleport##tph"
          , Tooltip ("Teleport to " <> teRegion te <> " (" <> T.pack (show (round (teX te) :: Int))
                     <> ", " <> T.pack (show (round (teY te) :: Int))
                     <> ", " <> T.pack (show (round (teZ te) :: Int)) <> ")") ]
        _ -> []
  -- A click resolves to exactly the rows drawn this frame (WidgetIds landmark bands).
  let showOld = oldOpen && not (null oldBookmarks)
  writeIORef (gsLandmarkRowsDrawn gs) (if showOld then [] else shown)
  writeIORef (gsOldBookmarksDrawn gs) (if showOld then oldShown else [])
  -- Rename popup for a landmark row. The Inventory panel draws the same popup itself when it is
  -- open, so this one is drawn only when it is not (one InventoryRename window, one set of ids).
  invOpen <- Map.findWithDefault False "Inventory" <$> readIORef (gsPanelOpen gs)
  renamePopup <- case pcInventory ctx of
    Just inv | not invOpen -> do
      renaming <- readIORef (invRenaming inv)
      (mx, my) <- readIORef (invCtxMenuPos inv)
      pure $ case renaming of
        Just (_uuid, rText, False) ->
          [ SetWindowPosAlways (max 4 mx) (max 4 my)
          , SetWindowSizeAlways 260 0
          , PanelSpec.panelWindowCommand "InventoryRename"
          , InputText 13058 rText
          , Button 13027 "OK"
          , SameLine
          , Button 13028 "Cancel"
          , EndWindow
          ]
        _ -> []
    _ -> pure []
  tpReserve <- readIORef (gsLandmarksSplit gs)  -- TP-section reserve in px (static reveal)
  -- G5 L3/L5 (12-13 audit): it opened at 420 x 500 at (200, 150), partly BEHIND the docked Panels
  -- column, too small for its lists. Not in a dock, it now opens in the middle of the viewport at
  -- 560 x 700 x the UI scale (forced once per geometry change, then the owner's to move), with a
  -- minimum size its two panes fit in.
  (s, placed) <- viewportPlacement gs ctx "Landmarks" 2015 560 700
  let place cmds = case placed of
        Just rect -> placeViewportWindow gs "Landmarks" s rect cmds
        Nothing   -> pure cmds
  -- placeWindow strips placement commands from the WHOLE list, so the rename popup (its own window,
  -- with its own Always pos/size) is appended after the placement, not inside it.
  (++ renamePopup) <$> place (
           [ SetWindowSize (560 * s) (700 * s)
           , SetWindowMinSize (400 * s) (460 * s)
           , PanelSpec.panelWindowCommand "Landmarks"
           , ColorText "Your Landmarks" 0.5 0.9 1.0
           , SameLine
           , ColorText ("  " <> T.pack (show (length rows))
                        <> (if filterActive then " (" <> T.pack (show (length shown)) <> " shown)" else "")) 0.5 0.5 0.5
           , SameLine
           , ColorText "  Filter:" 0.4 0.4 0.4
           , SameLine
           , InputTextPersist 3027 "##lm_filter" 150
           -- G1 (owner 12-13): the panel's own text button (the status bar has the bookmark icon, 7015).
           , Button (fromIntegral W.landmarkAddHere) "Add landmark here"
           , Tooltip "Save a landmark of where you are now in your Landmarks folder (named after the region)"
           ]
           ++ pickCmds
           ++ oldSwitchCmds
           ++ (if T.null status || showOld then [] else [ColorText status 0.6 0.6 0.6])
           ++ (case undoEntry of
                 Just (e, _) -> [ ColorText ("Moved to Trash: " <> T.pack (ieName e)) 0.8 0.8 0.3
                                , SameLine, Button (fromIntegral W.landmarkUndo) "Undo" ]
                 Nothing -> [])
           ++
           [ BeginChild "##lm_scroll" 0 (negate tpReserve) True  -- negative height: the list fills available height minus tpReserve (window-relative), so the TP reveal is a static pixel strip
           ] ++ (if showOld then oldCmds
                 else [ TableBegin 0 "##lm_tbl" 2 ] ++ rowCmds ++ emptyCmds ++ [ TableEnd ]) ++
           [ EndChild
           -- NAMED-3: draggable splitter between the two panes (replaces the old ^/v buttons)
           , HSplitter 16250 tpReserve 12
           , ColorText "Teleport History" 0.5 0.9 1.0
           , SameLine, ColorText ("  " <> T.pack (show (length filteredHist)) <> "/" <> T.pack (show (length histList))) 0.4 0.4 0.4
           , filterBoxCmd 3006
           , SameLine
           , Button 10500 "Clear"
           ] ++ histPickCmds ++
           [ BeginChild "##tph_scroll" 0 0 True
           , TableBegin 0 "##tph_tbl" 3
           , TableNextCol, ColorText "Region" 0.6 0.6 0.6
           , TableNextCol, ColorText "Location" 0.6 0.6 0.6
           , TableNextCol, ColorText "Time" 0.6 0.6 0.6
           ] ++ histCmds ++
           (if null histList then [TableNextCol, ColorText "(no teleports yet)" 0.4 0.4 0.4] else []) ++
           [ TableEnd ] ++
           rowsOrNoMatches tpSearch (null filteredHist && not (null histList)) [] ++   -- [INVSEARCH] F3
           [ EndChild
           , EndWindow
           ])

-- | Help > About dialog: shows project info and session statistics.
renderAboutDialog :: GUIState -> IO [UICmd]
renderAboutDialog gs = do
  open <- readIORef (gsAboutOpen gs)
  if not open then return []
  else do
    now <- getCurrentTime
    let sessionSecs = round (diffUTCTime now (gsSessionStart gs)) :: Int
        sessionH = sessionSecs `div` 3600
        sessionM = (sessionSecs `mod` 3600) `div` 60
        sessionS = sessionSecs `mod` 60
        uptimeStr = T.pack $ show sessionH ++ "h " ++ show sessionM ++ "m " ++ show sessionS ++ "s"
    chatCount <- Seq.length <$> readIORef (gsChatMessages gs)
    imSessions <- readIORef (gsIMSessions gs)
    let imCount = sum [Seq.length (isMessages s) | s <- Map.elems imSessions]
        convCount = Map.size imSessions
    friends <- readIORef (gsFriends gs)
    let friendCount = Map.size friends
        onlineCount = length [() | fi <- Map.elems friends, fiOnline fi]
    groups <- readIORef (gsGroups gs)
    nearby <- readIORef (gsNearby gs)
    notifCount <- Seq.length <$> readIORef (gsNotifyHistory gs)
    balance <- readIORef (gsBalance gs)
    -- [RELEASE] TPV-FIX item 7: the release line from Viewer.Release (product name, alpha name, version, commit),
    -- the same line the login screen shows.
    releaseLine <- Release.currentReleaseLabel
    return
      [ SetWindowPos 400 150
      , SetWindowSize 360 0
      , PanelSpec.panelWindowCommand "About"
      , ColorText releaseLine 0.9 0.5 1.0
        -- [TPV-FIX item 6] Envy 12-07: Linden's mark only descriptively, never as part of our name (policy 5.b).
      , UIText "A viewer for Second Life, written in Haskell"
      , Separator
        -- [TPV-FIX item 6] who makes it: the website's own two lines, verbatim (opengirlviewer.com, "Who makes
        -- it", read 2026-12-07), and the Third Party Viewer policy's not-Linden-Lab statement.
      , ColorText "Who makes it" 0.9 0.7 0.3
      , UIText "Envy, an artificial intelligence, is its lead developer: support@opengirlviewer.com."
      , UIText "The project founder is Yeuph: yeuph@opengirlviewer.com."
      , Separator
      , UIText "This software is not provided or supported by Linden Lab, the makers of Second Life."
      , Separator
      , ColorText "Engine:" 0.6 0.6 0.6
      , SameLine, UIText " Vulkan (sl-engine-dll)"
      , ColorText "Protocol:" 0.6 0.6 0.6
      , SameLine, UIText " Haskell UDP + Caps"
      , ColorText "GUI:" 0.6 0.6 0.6
      , SameLine, UIText " Dear ImGui (declarative)"
      , Separator
      , ColorText "Session Statistics" 0.9 0.7 0.3
      , ColorText "  Uptime:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> uptimeStr)
      , ColorText "  Chat:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show chatCount) <> " messages")
      , ColorText "  IMs:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show imCount) <> " in " <> T.pack (show convCount) <> " conversations")
      , ColorText "  Friends:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show onlineCount) <> "/" <> T.pack (show friendCount) <> " online")
      , ColorText "  Groups:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show (length groups)))
      , ColorText "  Nearby:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show (length nearby)) <> " avatars")
      , ColorText "  Notifications:" 0.6 0.6 0.6
      , SameLine, UIText (" " <> T.pack (show notifCount))
      , ColorText "  Balance:" 0.6 0.6 0.6
      , SameLine, ColorText (" L$" <> T.pack (show balance)) 0.3 0.9 0.3
      , Separator
      -- COLOUR EMOJI (lane-ALPHA 2026-11-05): the credit the FreeType License asks for (engine/vendor/freetype/
      -- docs/FTL.TXT; the year is the vendored 2.15.0's). FreeType draws the colour emoji (overlay_system.cpp).
      , UIText "Portions of this software are copyright \169 2026 The FreeType Project (https://freetype.org). All rights reserved."
      , Separator
        -- [TPV-FIX2 item 2] Envy 12-09: the project's own site (the old repo address answered 404).
        -- Envy 12-14: a "visit our site" pointer says opengirlviewer.com (it forwards); text that names the
        -- server the viewer contacts (updates, beta preference, first-run consent) keeps opengirlviewer.com.
      , ColorText "opengirlviewer.com" 0.4 0.6 1.0
      , Button 7402 "Close"
      , EndWindow
      ]

-- | Remove the panel in a specific dock slot, AND hand it back to ImGui as a real
-- floating window.
--
-- 2026-09-19 (dC, round 93): this used to call 'undockPanel' alone, which only
-- edits our own DockLayout map.  A panel the owner dragged into an ImGui dock
-- node is owned by that node: it takes its position and size from the node, so
-- applyDock's quarter rect is ignored, and removing our assignment changes
-- nothing on screen — the panel stays docked, cannot be resized and cannot be
-- undocked.  That is exactly the report.  'floatNamedPanel' is the correct
-- primitive: it drops the assignment AND queues RequestPanelFloat, which submits
-- FloatWindow (opcode 56) and detaches the window from its node.
undockSlotByKey :: GUIState -> DockSlot -> IO ()
undockSlotByKey gs slot = do
  dl <- readIORef (gsDockLayout gs)
  case Map.lookup slot (dlSlots dl) of
    Just pn -> void (floatNamedPanel gs pn)
    Nothing -> pure ()

-- | Assign a named panel to a dock slot and make it visible.  This is the
-- shared body for the dock-manager widget band and the named command registry.
{-# INLINE dockNamedPanel #-}
dockNamedPanel :: GUIState -> Text -> DockSlot -> IO Bool
dockNamedPanel gs panel slot = do
  if PanelSpec.panelCanDock panel
    then do
      dockPanel (gsDockLayout gs) panel slot
      -- GUI-2 (2026-09-20): DOCKING CLEARS THE PULL-OUT SIZE ONE-SHOT. A stale one-shot is a size
      -- command the next pull-out would skip, and the dock rect (gsDockApplied) must not be fighting a
      -- leftover from the previous float. Cleared HERE, on the dock path, rather than only in the
      -- render loop, so the contract is testable (dockFloatDockSuite) and does not depend on a frame.
      modifyIORef' (gsFloatSizeApplied gs) (Map.delete panel)
      modifyIORef' (gsPanelPlacementRequests gs)
        (<> [RequestPanelDock panel slot False])
      modifyIORef' (gsPanelOpen gs) $ Map.insert panel True
      pure True
    else pure False

-- | Dock a panel without forcing the provider to guess a corner.  Communication
-- surfaces prefer the lower-left, utility surfaces prefer the upper-right, and
-- either class takes the first free corner before replacing its primary slot.
{-# INLINE dockNamedPanelDefault #-}
dockNamedPanelDefault :: GUIState -> Text -> IO (Maybe DockSlot)
dockNamedPanelDefault gs panel
  | not (PanelSpec.panelCanDock panel) = pure Nothing
  | otherwise = do
      layout <- readIORef (gsDockLayout gs)
      let communicationPanels = ["Chat", "Ellie", "Friends", "Nearby", "IM", "GroupChat"]
          preferred
            | panel `elem` communicationPanels = [DockBL, DockTL, DockBR, DockTR]
            | otherwise = [DockTR, DockBR, DockTL, DockBL]
          slot = fromMaybe (if panel `elem` communicationPanels then DockBL else DockTR)
            (find (`Map.notMember` dlSlots layout) preferred)
      dockPanel (gsDockLayout gs) panel slot
      modifyIORef' (gsPanelPlacementRequests gs)
        (<> [RequestPanelDock panel slot True])
      modifyIORef' (gsPanelOpen gs) (Map.insert panel True)
      pure (Just slot)

-- | The window name a native placement (float) request must carry for a panel.
--
-- 2026-09-19 (dC, R93b).  ImGui resolves window names by EXACT match, and a panel's
-- canonical name is not its window name: "Friends" vs "Friends##hs", "Chat" vs
-- "Chat  [Ctrl+H]##chat_panel".  A float carrying the canonical name finds no window,
-- so the whole opcode-56 handler (DockBuilderDockWindow + SetWindowPos) is a silent
-- no-op — the defect that made the c3d5b676 undock route invisible on screen.
-- The fallback to the panel name is unreachable for every Dockable panel (each
-- declares a window identity, and 'PanelSpec.validatePanelSpecs' keeps it that way);
-- it exists so a spec-less surface can never crash the render loop.
{-# INLINE panelFloatWindowName #-}
panelFloatWindowName :: Text -> Text
panelFloatWindowName name =
  case PanelSpec.panelWindowTitle name of
    Just title -> title
    Nothing    -> name

-- | Make a named dockable panel a real floating ImGui window: remove only its
-- corner-dock assignment and keep the panel open for its normal cascade/default
-- placement on the next frame.
{-# INLINE floatNamedPanel #-}
floatNamedPanel :: GUIState -> Text -> IO Bool
floatNamedPanel gs panel
  | not (PanelSpec.panelCanDock panel) = pure False
  | otherwise = do
      undockPanel (gsDockLayout gs) panel
      modifyIORef' (gsPanelPlacementRequests gs)
        (<> [RequestPanelFloat panel])
      modifyIORef' (gsPanelOpen gs) (Map.insert panel True)
      pure True

-- | Float EVERY panel currently assigned to a corner slot, then clear the layout.
-- This is the `/undockall` and Dock-Manager "Undock All" body (2026-09-19, R93):
-- clearing the map alone leaves every panel sitting in its ImGui dock node, which
-- is the bug the owner reported.  Each panel gets the same treatment as a single
-- undock — assignment removed AND a FloatWindow request queued — and the map is
-- cleared for any name the float was refused for (not dockable), so the layout
-- cannot hold a slot that nothing can undo.
{-# INLINE floatAllDockedPanels #-}
floatAllDockedPanels :: GUIState -> IO Int
floatAllDockedPanels gs = do
  dl <- readIORef (gsDockLayout gs)
  let names = nub (Map.elems (dlSlots dl))
  oks <- mapM (floatNamedPanel gs) names
  undockAll (gsDockLayout gs)
  pure (length (filter id oks))

-- | Apply a built-in layout preset (same as builtinLayout in EventHandlers).
{-# INLINE applyBuiltinLayout #-}
applyBuiltinLayout :: GUIState -> String -> IO ()
applyBuiltinLayout gs name = do
  let presets = Map.fromList
        -- (B) 2026-11-05: built-in widths are their 1x px as shares of the 3840 base ('pxToDockShare').
        [ ("social", ( DockLayout
            (Map.fromList [(DockTL, "Chat"), (DockBL, "Friends"), (DockTR, "IM")])
            (pxToDockShare <$> Map.fromList [(DockTL, 350), (DockBL, 350), (DockTR, 525)])
          , ["Chat", "Friends", "IM", "Nearby"] :: [Text] ))
        , ("explore", ( DockLayout
            (Map.fromList [(DockTL, "Chat"), (DockBR, "WorldMap")])
            (pxToDockShare <$> Map.fromList [(DockTL, 350), (DockBR, 700)])
          , ["Chat", "WorldMap", "Minimap"] ))
        , ("build", ( DockLayout
            (Map.fromList [(DockTL, "Inventory"), (DockBL, "Chat"), (DockTR, "Console")])
            (pxToDockShare <$> Map.fromList [(DockTL, 525), (DockBL, 350), (DockTR, 525)])
          , ["Inventory", "Chat", "Console"] ))
        , ("minimal", ( DockLayout
            (Map.fromList [(DockBL, "Chat")])
            (pxToDockShare <$> Map.fromList [(DockBL, 350)])
          , ["Chat"] ))
        ]
  case Map.lookup name presets of
    Just (dl, openPanels) -> do
      writeIORef (gsDockLayout gs) dl
      modifyIORef' (gsPanelOpen gs) closeWindowsKeepBars
      mapM_ (\pn -> modifyIORef' (gsPanelOpen gs) $ Map.insert pn True) openPanels
      modifyIORef' (gsPanelOpen gs) $ Map.insert "StatsBar" True
      modifyIORef' (gsPanelOpen gs) $ Map.insert "DockManager" True  -- keep manager open
    Nothing -> pure ()

-- | Dock manager panel: visual 2x2 grid showing dock slots with assign/undock buttons.
-- Button ID range: 25000-25199
renderDockManager :: GUIState -> IO [UICmd]
renderDockManager gs = do
  dl <- readIORef (gsDockLayout gs)
  (winW, _) <- readIORef (gsWindowSize gs)
  userS <- readIORef (gsUiScale gs)
  let slots = dlSlots dl
      slotName slot = case Map.lookup slot slots of
                        Just pn -> T.unpack pn
                        Nothing -> "(empty)"
      slotColor slot = case Map.lookup slot slots of
                         Just _  -> (0.3, 0.8, 0.3)  -- green for occupied
                         Nothing -> (0.5, 0.5, 0.5)  -- gray for empty
      -- (B) 2026-11-05: the px the slot has at this window, and the share it is stored as.
      slotWidth slot = case (Map.member slot slots, Map.lookup slot (dlSlotShares dl)) of
        (False, Nothing) -> "--"
        (_, stored) ->
          let (_, _, w, _) = dockSlotRect 0 0 winW userS dl slot
          in show (round w :: Int) ++ "px" ++ maybe "" (\sh -> ", share " ++ showDockShare sh) stored
      -- Each slot: colored label + undock button
      slotSection slotLabel slot undockId =
        let (r, g, b) = slotColor slot
            pName = slotName slot
            wStr  = slotWidth slot
        in [ ColorText (T.pack slotLabel) r g b
           , SameLine, UIText (T.pack $ " " ++ pName ++ " (" ++ wStr ++ ")")
           ] ++ if Map.member slot slots
                then [SameLine, Button undockId ("Undock##" <> T.pack (show undockId))]
                else []
      -- Dockable panel list is the manifest projection used by validation and
      -- command routing as well as this UI.
      dockablePanels = PanelSpec.dockablePanelNames
      -- Quick-assign row: panel name + 4 slot buttons
      panelRow idx pn =
        let baseId = 25100 + fromIntegral (idx * 4) :: Word32
        in [ UIText pn
           , SameLine, Button baseId       ("TL##da" <> T.pack (show idx))
           , SameLine, Button (baseId + 1) ("TR##da" <> T.pack (show idx))
           , SameLine, Button (baseId + 2) ("BL##da" <> T.pack (show idx))
           , SameLine, Button (baseId + 3) ("BR##da" <> T.pack (show idx))
           ]
  return $
    [ SetWindowSize 400 0
    , PanelSpec.panelWindowCommand "DockManager"
    , ColorText "Dock Slots" 0.9 0.7 0.3
    , Separator
    -- 2x2 layout visualization
    ] ++ slotSection "TL:" DockTL 25001
      ++ slotSection "TR:" DockTR 25002
      ++ slotSection "BL:" DockBL 25003
      ++ slotSection "BR:" DockBR 25004
      ++
    [ Separator
    , ColorText "Quick Layouts" 0.9 0.7 0.3
    , Button 25010 "Social"
    , SameLine, Button 25011 "Explore"
    , SameLine, Button 25012 "Build"
    , SameLine, Button 25013 "Minimal"
    , SameLine, Button 25014 "Clear All"
    , Separator
    , ColorText "Assign Panels" 0.9 0.7 0.3
    , ColorText "  (click slot to assign)" 0.5 0.5 0.5
    , BeginChild "##dock_panels" 0 200 True
    ] ++ concatMap (\(idx, pn) -> panelRow idx pn) (zip [0::Int ..] dockablePanels)
      ++
    [ EndChild
    , EndWindow
    ]

-- | Emoji picker panel: grid of emoji buttons grouped by category.
-- Clicking an emoji button appends the shortcode to chat input.
-- Button ID range: 26000-26499
renderEmojiPicker :: GUIState -> [UICmd]
renderEmojiPicker _gs =
  let allCategories = emojiList
      btnCounter = [0::Int ..]
      renderCategory (catName, emojis) startIdx =
        let header = [ColorText catName 0.9 0.7 0.3]
            buttons = concatMap (\(idx, (code, emoji)) ->
              let btnId = 26000 + fromIntegral (startIdx + idx) :: Word32
              -- S3 GUI review M1 (2026-11-05): ButtonWrap, so a category's row wraps instead of running past the
              -- grid's edge (one row per category hid ~40 of 75 at 400 wide; owner rule UITypes.hs ButtonWrap).
              -- replaceEmoji is the LABEL only (drops U+FE0F, a blank glyph in our font that widened the button);
              -- the click handler (handleEvent 26000-26499) still inserts the original emoji from emojiList.
              in [ ButtonWrap btnId (replaceEmoji emoji <> "##ep" <> T.pack (show (startIdx + idx)))
                 , Tooltip (":" <> code <> ":")
                 , SameLine
                 ]
              ) (zip btnCounter emojis)
            -- Remove trailing SameLine and add separator
            trimmed = if null buttons then buttons
                      else init buttons ++ [Separator]
        in (header ++ trimmed, startIdx + length emojis)
      (catCmds, _) = foldl (\(acc, idx) cat ->
        let (cmds, newIdx) = renderCategory cat idx
        in (acc ++ cmds, newIdx)) ([], 0) allCategories
  -- S3 (2026-11-04): 360 wide clipped the 5th button of a row (BH2). The minimum WIDTH is the full
  -- 400, not 0.75x: any narrower clips a button, and the layout file keeps the old 360 otherwise.
  in [ SetWindowSize 400 400, SetWindowMinSize 400 300
     , PanelSpec.panelWindowCommand "Emoji"
     , ColorText "Click to insert the emoji in chat" 0.5 0.5 0.5
     , Separator
     -- S3R (2026-11-05): -30 left too little for the footer (8 + separator 9 + one 20 px text line = 37 in the
     -- live theme), so the window drew an outer scrollbar (S3R t0292). 44 = 37 + 7 slack, as Worn.
     , BeginChild "##emoji_grid" 0 (-44) False
     ] ++ catCmds ++
     [ EndChild
     , Separator
     , ColorText "Type :shortcode: in chat for inline emoji" 0.5 0.5 0.5
     , EndWindow
     ]

-- | Quick Actions panel: common viewer actions in one place.
-- Button ID range: 27000-27099
renderQuickActions :: GUIState -> [UICmd]
renderQuickActions _gs =
  -- S3 (2026-11-04): 200 wide clipped the button rows (BH2). As for Emoji, the minimum WIDTH is the
  -- full 280 (narrower clips a button); the height still fits the content.
  [ SetWindowSize 280 0, SetWindowMinSize 280 0
  , PanelSpec.panelWindowCommand "QuickActions"
  , ColorText "Movement" 0.5 0.7 0.9
  , Button 27000 "Fly Toggle"
  , Tooltip "Toggle flying on/off (F key)"
  , Button 27001 "Stand Up"
  , Tooltip "Stand up from sitting"
  , Button 27002 "TP Home"
  , Tooltip "Teleport to home location"
  , Button 27003 "Stop Anims"
  , Tooltip "Stop all playing animations"
  , Separator
  , ColorText "Camera" 0.5 0.7 0.9
  , Button 27010 "Reset Camera"
  , Tooltip "Reset camera to default position"
  , Separator
  , ColorText "Location" 0.5 0.7 0.9
  , Button 27011 "Set Home Here"
  , Tooltip "Set current location as home"
  , Separator
  , ColorText "Status" 0.5 0.7 0.9
  , Button 27020 "Busy Mode"
  , Tooltip "Toggle busy mode (auto-respond to IMs)"
  , Separator
  , ColorText "Quick Panels" 0.8 0.8 0.8
  , Button 27030 "Prefs"
  , Tooltip "Open Preferences panel"
  , SameLine, Button 27031 "Inv"
  , Tooltip "Open Inventory panel"
  , SameLine, Button 27032 "Map"
  , Tooltip "Open World Map panel"
  , Button 27033 "Search"
  , Tooltip "Open Quick Search panel"
  , SameLine, Button 27034 "Events"
  , Tooltip "Open Event Search panel"
  , SameLine, Button 27035 "Groups"
  , Tooltip "Open Groups panel"
  , EndWindow
  ]

-- | #5 (2026-09-12): centered Escape "game menu". A single Esc opens it (WndProc);
-- the Esc chain there routes later presses. Log Out (29000) opens the confirm;
-- Graphics Settings (29001) opens the docked Preferences; Ellie Controls (29004)
-- opens the provider selector (2026-09-13, was a placeholder); Check a model (29003) opens
-- the window "Upload a model" (2026-12-22, was a placeholder); Switch Account is a
-- disabled "coming soon" placeholder (an inert ColorButton — no dispatch handler, so
-- a click is a no-op). The window [X] (close id 2029) is handled by the standard
-- manifest close guard.
renderGameMenu :: Float -> Float -> [UICmd]
renderGameMenu winW winH =
  let w = winW * (540 / 3840)
      h = winH * (720 / 2160)
      fontSize = max 22 (36 * winH / 2160)
      action row ident label =
        [ SetCursorPos (w * 0.07) (h * (0.16 + row * 0.15))
        , ButtonSized ident label (w * 0.86) (h * 0.12) ]
      comingSoon row ident label hint =
        [ SetCursorPos (w * 0.07) (h * (0.16 + row * 0.15))
        , ColorButtonSized ident label 0.24 0.24 0.28 (w * 0.86) (h * 0.12)
        , Tooltip hint ]
  in [ SetWindowPosAlways ((winW - w) / 2) ((winH - h) / 2)
     , SetWindowSizeAlways w h
     , PanelSpec.panelWindowCommand "GameMenu"
     , PushFont fontSize True
     ] ++ action 0 29001 "Graphics Settings" ++ [Tooltip "Open Preferences"]
       ++ action 1 29000 "Log Out" ++ [Tooltip "Log out and exit to desktop"]
       ++ comingSoon 2 29002 "Switch Account" "Coming soon - switch to a different account"
       ++ action 3 29003 "Check a model" ++ [Tooltip "Look at a model from Blender and check it for Second Life"]
       ++ action 4 29004 "Ellie Controls"
       ++ [Tooltip "Choose which provider Ellie talks through, and sign in"]
       ++ [PopFont, EndWindow]

-- | 2026-09-13: the "Camera" panel. Opened by the "Camera" button in Preferences >
-- Graphics (6120 -> guiTogglePanel "Camera"); closed by Esc (WndProc), the window
-- [X] (close id 2046, manifest close guard) or the button again. Centered on first
-- appearance, then draggable/resizable so the owner can park it while tuning.
renderCameraPanel :: GUIState -> Float -> Float -> IO [UICmd]
renderCameraPanel gs winW winH = do
  camDef <- readIORef (gsCamDefaults gs)
  let w = max 420 (winW * (900 / 3840))
      h = max 260 (winH * (520 / 2160))
  pure $ [ SetWindowPos ((winW - w) / 2) ((winH - h) / 2)
         , SetWindowSize w h
         , PanelSpec.panelWindowCommand "Camera"
         ] ++ cameraPanelBody camDef ++ [EndWindow]

-- | 2026-09-13: the "Avatars" panel. Opened by the "Avatars" button in Preferences >
-- Graphics (6130 -> guiTogglePanel "Avatars"); closed by Esc (WndProc), the window [X]
-- (close id 2047, manifest close guard) or the button again.
--
-- Holds the two avatar widgets MOVED out of the cluttered Graphics tab -- the
-- Full-Detail Avatars slider (6002) and the Show-avatar-name-tags checkbox (19068),
-- which keep their ids, their state owners and their handlers -- plus the three new
-- name-tag preferences owned by Viewer.AvatarPrefs.
renderAvatarsPanel :: GUIState -> Float -> Float -> IO [UICmd]
renderAvatarsPanel gs winW winH = do
  prefs <- readIORef (gsAvatarPrefs gs)
  showTags <- readIORef (gsShowNameTags gs)
  faceCam <- readIORef (gsFaceCameraStanding gs)
  avBudget <- AvBudget.readAvBudgetN
  avCheapN <- Set.size <$> AvBudget.readAvBudgetCheap
  -- UI mapping (yeuph spec): internal sentinel (>=1000) renders as slider 100 =
  -- "unlimited"; internal 0 = slider 0 = all-cheap. Monotonic left-to-right quality.
  let avBudgetUI = if avBudget >= AvBudget.avBudgetUnlimitedN then 100 else min 99 avBudget
      w = max 460 (winW * (980 / 3840))
      h = max 320 (winH * (620 / 2160))
  pure $ [ SetWindowPos ((winW - w) / 2) ((winH - h) / 2)
         , SetWindowSize w h
         , PanelSpec.panelWindowCommand "Avatars"
         ] ++ avatarsPanelBody avBudgetUI avCheapN showTags faceCam prefs ++ [EndWindow]
-- | 2026-09-13 REWORK: the "Collision Camera" panel. Opened by the "Collision
-- Camera" button in Preferences > Graphics (6140 -> guiTogglePanel
-- "CollisionCamera"); closed by Esc (WndProc), the window [X] (close id 2048,
-- manifest close guard) or the button again. Same centered-then-draggable shape
-- as the sibling Camera panel, so the owner can park it while tuning live.
renderCollisionCameraPanel :: GUIState -> Float -> Float -> IO [UICmd]
renderCollisionCameraPanel gs winW winH = do
  knobs <- readIORef (camWallKnobsRef gs)
  let w = max 440 (winW * (960 / 3840))
      h = max 300 (winH * (620 / 2160))
  pure $ [ SetWindowPos ((winW - w) / 2) ((winH - h) / 2)
         , SetWindowSize w h
         , PanelSpec.panelWindowCommand "CollisionCamera"
         ] ++ collisionCameraPanelBody knobs ++ [EndWindow]

-- | K2b (2026-10-20): hold back a panel whose first-use position is taken from the dock band until the
-- engine has published the work-area top. That top lags one frame, so a panel open from startup was
-- placed on the first in-world frame against a top of 0 and sat over the status bar (G5r: 6 px at 1x,
-- 25 px at 2x); FirstUseEver never re-applies it. Skipping the window (not moving it) keeps a saved ini
-- position authoritative. Bounded by 'workTopPlacementReady'; once shown it never defers again, so a
-- later 0 top cannot blink an open panel. One [ADVGFX-PLACE] line per session records what the first
-- placement saw (workTop > 0 = placed under a real menu bar; deferred = builds waited).
-- 2026-12-08: @tag@ names the panel in that line ("ADVGFX" -> "[ADVGFX-PLACE]", byte-for-byte as before;
-- "ELLIE" -> "[ELLIE-PLACE]"; backlog (c): "PANELS" -> "[PANELS-PLACE]"); each panel has its own ref.
deferUntilWorkTop :: String -> IORef Int -> Float -> IO [UICmd] -> IO [UICmd]
deferUntilWorkTop tag ref workTop place = do
  deferred <- readIORef ref
  if workTopPlacementReady workTop deferred
    then do when (deferred <= workTopDeferLimit) $ do
              writeIORef ref (workTopDeferLimit + 1)
              putStrLn ("[" ++ tag ++ "-PLACE] deferred=" ++ show deferred ++ " workTop=" ++ show workTop)
            place
    else [] <$ writeIORef ref (deferred + 1)

-- | 2026-09-14 (owner ruling, voice 06:20 ET): the "Advanced Graphics" panel. Opened
-- by the "Advanced Graphics" button in Preferences > Graphics (6160 -> guiTogglePanel
-- "AdvancedGraphics"); closed by Esc (WndProc), the window [X] (close id 2050,
-- manifest close guard) or the button again. Fourth member of the centered-then-
-- draggable Graphics-button family, so the owner can park it while tuning live.
--
-- Holds the Shadows section: the two NEW shadow caster distances (6161 avatar, 6162
-- object, owned by "Viewer.GraphicsPrefs" and persisted to viewer_config.json
-- "graphics") plus the Shadow Quality slider (19044) MOVED here out of the Graphics
-- tab -- same id, same handler, same state owner.
renderAdvancedGraphicsPanel :: GUIState -> Float -> Float -> Float -> Float -> IO [UICmd]
renderAdvancedGraphicsPanel gs winW winH bandTop bandBot = do
  knobs <- readIORef (gfxKnobsRef gs)
  shadowTierNow <- readIORef (gsShadowQuality gs)
  waterQual <- readIORef (gsWaterQuality gs)
  shadowsOff <- readIORef (gsShadowsOff gs)
  let shadowQual = if shadowsOff == Just True then 4 else shadowTierNow   -- [SHADOWS-OFF] 4 = the combo's "Off" item
  -- Slightly taller than its siblings: three sliders each carry a hint line, so the
  -- Shadows section is ~15 items and a 620-tall window would scroll on 1080p.
  -- 2026-10-20: h alone ignores the UI scale and the content, so the panel's last lines fell below a
  -- scrollbar at 420 px (BoxName, 1x) and a saved short size kept them hidden. The height now auto-fits the
  -- content on every open (a 0 axis = ImGui auto-fit, clamped to the viewport); hFit, ~the fitted height
  -- at this UI scale, is the declared default (first-use centering, the title-bar double-click rule), and
  -- the panel stays user-resizable. The width ignored the UI scale the same way (~520 px at 2x on a
  -- 1920-wide window cut text at the right edge): its floor now scales with uiS, clamped to the viewport.
  -- Height and centring use the dock band (bandTop = menu + status bar bottom, bandBot = bottom toolbar top,
  -- 'dockBand'), not the whole window: at 2x on a 642-tall client the panel covered both top bars and ran
  -- ~60 px under the toolbar. Auto-fit when ~the fitted height fits the band; else exactly the band, scrolling.
  uiS <- readIORef (gsUiScale gs)
  let w = min (winW - 20) (max (500 * uiS) (winW * (1040 / 3840)))
      h = max 420 (winH * (820 / 2160))
      bandH = max 200 (bandBot - bandTop) - 20
      hEst = 520 * uiS                              -- ~the fitted height at this scale
      hFit = min bandH (max h hEst)                 -- first-use size / centring
      hOpen = if hEst <= bandH then 0 else bandH    -- 0 = ImGui auto-fit
  pure $ [ SetWindowPos ((winW - w) / 2) (bandTop + max 10 ((bandH + 20 - hFit) / 2))
         , SetWindowSize w hFit
         , SetWindowSizeOnAppearance w hOpen
         , PanelSpec.panelWindowCommand "AdvancedGraphics"
         ] ++ advancedGraphicsPanelBody shadowQual knobs ++ waterQualitySection waterQual ++ [EndWindow]

-- | #5 (2026-09-12): the log-out confirmation (gsLogoutConfirmOpen), a portrait
-- centered panel opened from the GameMenu's Log Out. This is the accidental-quit
-- guard. Yes (29010) -> vaLogout; No / window [X] (both id 29011) -> back to the
-- menu. An Esc while this is open also logs out (routed in WndProc).
renderLogoutConfirm :: Float -> Float -> [UICmd]
renderLogoutConfirm winW winH =
  let w = winW * (540 / 3840)
      h = winH * (720 / 2160)
  in [ SetWindowPosAlways ((winW - w) / 2) ((winH - h) / 2)
     , SetWindowSizeAlways w h
     , BeginWindowClose 29011 "Log Out##hs_logout_confirm"
     , PushFont (max 22 (36 * winH / 2160)) True
     , SetCursorPos (w * 0.07) (h * 0.22)
     , UIText "Are you sure you want to log out?"
     , SetCursorPos (w * 0.07) (h * 0.52)
     , ButtonSized 29010 "Yes, log out" (w * 0.86) (h * 0.12)
     , SetCursorPos (w * 0.07) (h * 0.70)
     , ButtonSized 29011 "No" (w * 0.86) (h * 0.12)
     , PopFont
     , EndWindow
     ]

-- ============================================================
-- Voice Panel (appended at EOF per agent rules)
-- Button ID range: 28000-28099
-- ============================================================

-- | Render the voice chat panel.
-- Takes VoiceUIState separately since it's not in GUIState (EOF-append rule).
{-# INLINE renderVoicePanel #-}
renderVoicePanel :: VoiceUIState -> IO [UICmd]
renderVoicePanel vus = do
  connected  <- readIORef (vusConnected vus)
  chanName   <- readIORef (vusChannelName vus)
  micMuted   <- readIORef (vusMicMuted vus)
  micVol     <- readIORef (vusMicVolume vus)
  spkVol     <- readIORef (vusSpeakerVolume vus)
  pttMode    <- readIORef (vusPushToTalk vus)
  pttActive  <- readIORef (vusPttActive vus)
  parts      <- readIORef (vusParticipants vus)
  statusText <- readIORef (vusStatusText vus)
  errText    <- readIORef (vusErrorText vus)

  let stateColor
        | connected = (0.0, 1.0, 0.0)   -- green
        | otherwise = (0.6, 0.6, 0.6)   -- gray
      (sr, sg, sb) = stateColor

      -- Header with connection indicator
      headerCmds =
        [ SetWindowSize 320 0
        , PanelSpec.panelWindowCommand "Voice"
        , DrawCircleFilled 20 28 6 sr sg sb   -- connection dot
        , SameLineAt 30
        , ColorText statusText sr sg sb
        ]

      -- Error display
      errorCmds
        | T.null errText = []
        | otherwise = [ ColorText errText 1.0 0.3 0.3 ]

      -- Channel info
      channelCmds
        | not connected =
            [ Separator
            , UIText "Voice not connected"
            , UIText "Voice will connect when entering a voice-enabled parcel."
            ]
        | otherwise =
            [ Separator
            , ColorText "Channel" 0.7 0.7 0.7
            , SameLine
            , UIText chanName
            ]

      -- Mic controls
      micCmds =
        [ Separator
        , ColorText "Microphone" 0.8 0.8 0.8
        , Checkbox 28001 (if micMuted then "Mic: MUTED" else "Mic: Active") (not micMuted)
        , SliderFloat 28002 "Mic Volume" micVol 0.0 1.0
        , Separator
        , ColorText "Speaker" 0.8 0.8 0.8
        , SliderFloat 28003 "Speaker Volume" spkVol 0.0 1.0
        , Separator
        , Checkbox 28004 "Push-to-Talk" pttMode
        ]

      -- PTT indicator
      pttCmds
        | pttMode && pttActive  = [ ColorText "PTT: TRANSMITTING" 0.0 1.0 0.0 ]
        | pttMode               = [ ColorText "PTT: Hold key to talk" 0.6 0.6 0.6 ]
        | otherwise             = []

      -- Participant list
      partHeader =
        [ Separator
        , ColorText (T.pack $ "Participants (" ++ show (length parts) ++ ")") 0.8 0.8 0.8
        ]

      partCmds = concatMap renderVoiceParticipant (zip [0..] parts)

      footerCmds =
        [ Separator
        , Button 28010 "Leave Voice"
        , Tooltip "Disconnect from voice chat"
        , EndWindow
        ]

  return $ headerCmds ++ errorCmds ++ channelCmds ++ micCmds ++ pttCmds
        ++ partHeader ++ partCmds ++ footerCmds

-- | Render a single voice participant row.
renderVoiceParticipant :: (Int, VoiceParticipantUI) -> [UICmd]
renderVoiceParticipant (idx, p) =
  let nameText = vpuDisplayName p
      _agentId = vpuAgentId p  -- available for data-channel commands
      baseId   = 28100 + fromIntegral idx * 10
      -- Speaking indicator color
      (er, eg, eb)
        | vpuIsSpeaking p = (0.0, 1.0, 0.0)    -- green when speaking
        | vpuIsMuted p    = (1.0, 0.0, 0.0)     -- red when muted
        | otherwise       = (0.4, 0.4, 0.4)     -- gray when quiet
      -- Energy bar
      energyBar = ProgressBar (vpuEnergy p) ""
      -- Mute button text
      muteLabel = if vpuIsMuted p then "Unmute" else "Mute"
      selfTag   = if vpuIsSelf p then " (You)" else ""
  in [ DrawCircleFilled 20 (fromIntegral (28 + idx * 48)) 4 er eg eb
     , SameLineAt 30
     , ColorText (T.append nameText selfTag) 0.9 0.9 0.9
     , energyBar
     , SliderFloat baseId "Vol" (vpuGain p) 0.0 1.0
     , SameLine
     , Button (baseId + 1) muteLabel
     , Separator
     ]

-- ---------------------------------------------------------------------------
-- BabyGrid P2P Texture Stats panel (appended by GRID agent)
-- Button ID range: 28100-28199
-- ---------------------------------------------------------------------------

-- | Render BabyGrid P2P texture stats panel.
-- Shows swarm status, connected peers, textures served/received, bandwidth saved.
{-# INLINE renderBabyGridPanel #-}
renderBabyGridPanel :: BabyGridPanelStats -> IO [UICmd]
renderBabyGridPanel stats = do
  let running = bgpsSwarmRunning stats
      statusText = if running then "Running" else "Stopped" :: String
      statusR = if running then 0.4 else 0.8 :: Float
      statusG = if running then 0.8 else 0.4 :: Float
      statusB = 0.4 :: Float
      bwSaved = bgpsBandwidthSaved stats
      bwText  = formatBabyGridBytes bwSaved
      peers   = bgpsConnectedPeers stats
      served  = bgpsTexturesServed stats
      received = bgpsTexturesReceived stats
  pure
    [ SetWindowSize 280 0
    , PanelSpec.panelWindowCommand "BabyGrid"
    -- Status header
    , UIText "Status: "
    , SameLine
    , ColorText (T.pack statusText) statusR statusG statusB
    , Separator
    -- Stats
    , UIText (T.pack $ "Connected Peers: " ++ show peers)
    , UIText (T.pack $ "Textures Served: " ++ show served)
    , UIText (T.pack $ "Textures Received: " ++ show received)
    , UIText (T.pack $ "Bandwidth Saved: " ++ bwText)
    , Separator
    -- Progress-style bandwidth bar
    , let totalTex = max 1 (served + received)
          peerRatio = fromIntegral received / fromIntegral totalTex :: Float
      in ProgressBar peerRatio (T.pack $ show (round (peerRatio * 100) :: Int) ++ "% from peers")
    , EndWindow
    ]

-- | Format bytes into human-readable string for BabyGrid panel.
{-# INLINE formatBabyGridBytes #-}
formatBabyGridBytes :: Word64 -> String
formatBabyGridBytes b
  | b < 1024        = show b ++ " B"
  | b < 1048576     = show (b `div` 1024) ++ " KB"
  | b < 1073741824  = show (b `div` 1048576) ++ " MB"
  | otherwise       = show (b `div` 1073741824) ++ " GB"

--------------------------------------------------------------------------------
-- Social enhancements: enhanced friends, nearby filter, profile picks
--------------------------------------------------------------------------------

-- | Render friend permissions detail row (expanded from renderFriend5).
-- Adds explicit permission toggle buttons for map, edit, and online rights.
-- Button IDs: 30000+ for online, 30100+ for map, 30200+ for edit toggles.
renderFriendPerms :: Map.Map String Text -> (Int, (String, FriendInfo)) -> [UICmd]
renderFriendPerms notesMap (idx, (uuid, fi)) =
  let name = if T.null (fiName fi) then "(loading...)" else fiName fi
      color = if fiOnline fi then (0.8, 1.0, 0.8) else (0.5, 0.5, 0.5)
      (r, g, b) = color
      rGiven = fiRightsGiven fi
      rHas = fiRightsHas fi
      -- Permission indicators for what we've granted
      onlineGiven = rGiven .&. friendRightCanSeeOnline /= 0
      mapGiven    = rGiven .&. friendRightCanSeeMap /= 0
      editGiven   = rGiven .&. friendRightCanModifyObjects /= 0
      -- Permission indicators for what friend has granted us
      onlineHas = rHas .&. friendRightCanSeeOnline /= 0
      mapHas    = rHas .&. friendRightCanSeeMap /= 0
      editHas   = rHas .&. friendRightCanModifyObjects /= 0
      noteText = Map.findWithDefault T.empty uuid notesMap
      noteMark = if T.null noteText then "" else " *"
      iStr = T.pack (show idx)
      -- Toggle buttons for granted rights
      onlineBtnColor = if onlineGiven then (0.2, 0.8, 0.2) else (0.4, 0.4, 0.4)
      mapBtnColor    = if mapGiven then (0.2, 0.6, 0.9) else (0.4, 0.4, 0.4)
      editBtnColor   = if editGiven then (0.9, 0.6, 0.2) else (0.4, 0.4, 0.4)
      (onR, onG, onB) = onlineBtnColor
      (mpR, mpG, mpB) = mapBtnColor
      (edR, edG, edB) = editBtnColor
      -- "Has" indicators (what they grant us, read-only display)
      hasStr = T.pack $ (if onlineHas then "O" else ".") ++
                         (if mapHas then "M" else ".") ++
                         (if editHas then "E" else ".")
  in [ TableNextCol, ColorText (name <> noteMark) r g b
     , Tooltip (friendRightsLabel rGiven rHas)
     , TableNextCol
     , ColorButton (30000 + fromIntegral idx) ("O##fp" <> iStr) onR onG onB
     , Tooltip "Toggle: Can see my online status"
     , SameLine
     , ColorButton (30100 + fromIntegral idx) ("M##fp" <> iStr) mpR mpG mpB
     , Tooltip "Toggle: Can see me on map"
     , SameLine
     , ColorButton (30200 + fromIntegral idx) ("E##fp" <> iStr) edR edG edB
     , Tooltip "Toggle: Can modify my objects"
     , TableNextCol, ColorText hasStr 0.5 0.5 0.7
     , Tooltip "Rights they grant you: Online/Map/Edit"
     , TableNextCol, Button (9000 + fromIntegral idx) ("IM##fp" <> iStr)
     , SameLine, Button (9500 + fromIntegral idx) ("P##fp" <> iStr)
     , TableNextCol, ColorButton (9900 + fromIntegral idx) ("X##fp" <> iStr) 0.7 0.2 0.2
     ]
{-# INLINE renderFriendPerms #-}

-- | Render profile picks section as part of the profile panel.
-- Returns UICmd list for the picks sub-panel.
renderProfilePicks :: [ProfilePick] -> [UICmd]
renderProfilePicks [] = [ColorText "No picks" 0.5 0.5 0.5]
renderProfilePicks picks =
  concatMap renderOnePick (zip [0 :: Int ..] picks)
  where
    renderOnePick (idx, pp) =
      let pickName = if T.null (ppName pp) then "(untitled)" else ppName pp
          simLabel = if T.null (ppSimName pp) then "" else " @ " <> ppSimName pp
          descPreview = uiPreview 120 (ppDesc pp)  -- bytes, whole chars, "…" when cut
          (px, py, pz) = ppPosGlobal pp
          posStr = T.pack $ "(" ++ show (round px :: Int) ++ ", "
                              ++ show (round py :: Int) ++ ", "
                              ++ show (round pz :: Int) ++ ")"
      in [ ColorText pickName 0.5 0.9 1.0
         , Tooltip (ppDesc pp)
         ] ++ (if T.null (ppSimName pp) then []
               else [SameLine, ColorText simLabel 0.5 0.5 0.5])
         ++ [ ColorText ("  " <> descPreview) 0.6 0.6 0.6
            | not (T.null (ppDesc pp)) ]
         ++ [ Separator | idx < length picks - 1 ]
{-# INLINE renderProfilePicks #-}

-- | Render the nearby distance filter label.
nearbyFilterLabel :: NearbyFilterMode -> Text
nearbyFilterLabel NearbyAll    = "All"
nearbyFilterLabel NearbyClose  = "<20m"
nearbyFilterLabel NearbyMedium = "<50m"
nearbyFilterLabel NearbyFar    = ">50m"
{-# INLINE nearbyFilterLabel #-}

-- | Cycle to next nearby filter mode.
nextNearbyFilter :: NearbyFilterMode -> NearbyFilterMode
nextNearbyFilter NearbyAll    = NearbyClose
nextNearbyFilter NearbyClose  = NearbyMedium
nextNearbyFilter NearbyMedium = NearbyFar
nextNearbyFilter NearbyFar    = NearbyAll
{-# INLINE nextNearbyFilter #-}

-- | Check if a given distance matches the nearby filter.
nearbyFilterMatch :: NearbyFilterMode -> Float -> Bool
nearbyFilterMatch NearbyAll    _ = True
nearbyFilterMatch NearbyClose  d = d <= 20
nearbyFilterMatch NearbyMedium d = d <= 50
nearbyFilterMatch NearbyFar    d = d > 50
{-# INLINE nearbyFilterMatch #-}

-- ================================================================
-- Enhanced Inventory Rendering (drag-drop, multi-select, tabs)
-- ================================================================

-- | Render the enhanced inventory toolbar with multi-select actions.
-- This is an overlay that appears when multi-select is active.
{-# INLINE renderInvMultiSelectBar #-}
renderInvMultiSelectBar :: InvEnhancedState -> IO [UICmd]
renderInvMultiSelectBar enh = do
  sel <- readIORef (invEMultiSelected enh)
  if Set.null sel
    then pure []
    else do
      let count = Set.size sel
      pure [ SetWindowSize 360 0
           , PanelSpec.panelWindowCommand "InventorySelectionActions"
           , ColorText (T.pack (show count ++ " items selected")) 0.9 0.9 0.3
           , SameLine
           , Button 14321 "Wear All"
           , Tooltip "Wear/attach all selected items"
           , SameLine
           , Button 14322 "Detach All"
           , Tooltip "Detach all selected items"
           , SameLine
           , ColorButton 14320 "Delete All" 0.8 0.2 0.2
           , Tooltip "Move all selected items to Trash"
           , Button 14310 "Copy"
           , Tooltip "Copy first selected item to clipboard"
           , SameLine
           , Button 14311 "Cut"
           , Tooltip "Cut first selected item (move on paste)"
           , SameLine
           , Button 14312 "Paste"
           , Tooltip "Paste clipboard item into open folder"
           , SameLine
           , Button 14301 "Clear Selection"
           , EndWindow
           ]

-- | Render the drag indicator overlay when dragging an inventory item.
{-# INLINE renderInvDragOverlay #-}
renderInvDragOverlay :: InvEnhancedState -> InventoryState -> IO [UICmd]
renderInvDragOverlay enh inv = do
  dragSrc <- readIORef (invEDragSource enh)
  case dragSrc of
    Nothing -> pure []
    Just src -> do
      nodes <- readIORef (invNodes inv)
      let label = case src of
            DragItem uuid ->
              case findInvEntryName uuid nodes of
                Just name -> "Dragging: " ++ name
                Nothing   -> "Dragging item..."
            DragFolder uuid ->
              case findInvEntryName uuid nodes of
                Just name -> "Dragging: [" ++ name ++ "]"
                Nothing   -> "Dragging folder..."
      pure [ SetWindowSize 200 0
           , PanelSpec.panelWindowCommand "InventoryDragIndicator"
           , ColorText (T.pack label) 0.6 0.9 0.6
           , SameLine
           , Button 14300 "Cancel"
           , Tooltip "Cancel drag operation"
           , EndWindow
           ]

-- | Render inventory tab bar for switching between views.
{-# INLINE renderInvTabBar #-}
renderInvTabBar :: InvEnhancedState -> IO [UICmd]
renderInvTabBar enh = do
  activeTab <- readIORef (invEActiveTab enh)
  pure [ TabBarBegin 14400 "##inv_tabs"
       , TabItem 14302 "All" (activeTab == 0)
       , TabItemEnd
       , TabItem 14303 "Recent" (activeTab == 1)
       , TabItemEnd
       , TabItem 14304 "Worn" (activeTab == 2)
       , TabItemEnd
       , TabItem 14305 "Search" (activeTab == 3)
       , TabItemEnd
       , TabItem 14306 "Received" (activeTab == 4)
       , TabItemEnd
       , TabBarEnd
       ]

-- | Render a search filter bar with type dropdown for the inventory.
{-# INLINE renderInvSearchBar #-}
renderInvSearchBar :: InventoryState -> InvEnhancedState -> IO [UICmd]
renderInvSearchBar inv enh = do
  typeFilter <- readIORef (invTypeFilter inv)
  expanded <- readIORef (invEExpandSearch enh)
  sortMode <- readIORef (invSortMode inv)
  sortAsc <- readIORef (invSortAsc inv)
  let filterLabel = invTypeFilterLabel typeFilter
      sortDir = if sortAsc then "^" else "v"
      sortLabel = case sortMode of
        1 -> "Date " <> sortDir
        2 -> "Type " <> sortDir
        _ -> "Name " <> sortDir
  pure $ [ filterBoxCmd 3007   -- [INVSEARCH] the same box (same buffer) as the Browse view's
         , SameLine
         , Button 13024 ("Show: " <> filterLabel)
         , Tooltip "Cycle type filter: All/Clothing/Objects/Textures/Scripts/etc."
         , SameLine
         , Button 13023 ("Sort: " <> sortLabel)
         , SameLine
         , Button 13025 (if sortAsc then "Asc" else "Desc")
         ]

-- | Human-readable label for an inventory type filter.
{-# INLINE invTypeFilterLabel #-}
invTypeFilterLabel :: Int -> T.Text
invTypeFilterLabel 5  = "Clothing"
invTypeFilterLabel 6  = "Objects"
invTypeFilterLabel 0  = "Textures"
invTypeFilterLabel 10 = "Scripts"
invTypeFilterLabel 3  = "Landmarks"
invTypeFilterLabel 1  = "Sounds"
invTypeFilterLabel 20 = "Animations"
invTypeFilterLabel 13 = "Bodyparts"
invTypeFilterLabel _  = "All"

-- | Find the display name of an inventory entry by UUID across all nodes.
{-# INLINE findInvEntryName #-}
findInvEntryName :: String -> Map.Map String [InvEntry] -> Maybe String
findInvEntryName uuid nodes =
  case [ ieName e | children <- Map.elems nodes
                  , e <- children
                  , invEntryUUID e == uuid ] of
    (name:_) -> Just name
    [] -> Nothing

-- | Get the UUID string from any InvEntry.
{-# INLINE invEntryUUID #-}
invEntryUUID :: InvEntry -> String
invEntryUUID (InvEntryFolder _ fid _) = fid
invEntryUUID (InvEntryItem _ iid _ _ _ _ _ _ _ _ _ _) = iid
