{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (Exception, bracket, finally, throwIO, try)
import Control.Monad (forM, forM_, replicateM, unless, when)
import Data.Bits (shiftR, xor)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.IORef
import Data.List (group, intercalate, isInfixOf, isPrefixOf, sort, stripPrefix, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word32, Word64)
import Data.Int (Int32, Int64)
import GHC.Clock (getMonotonicTimeNSec)  -- [ELLIE-AUTH r6] a fresh probe stamp for the header row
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
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..), exitFailure)
import System.FilePath ((</>), makeRelative, takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode(WriteMode), hClose, openTempFile, withBinaryFile)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS

import LLCommon.UUID (LLUUID(..), uuidToString, uuidFromString)
import LLMessage.RegionHandle (gridToRegionHandle)
import LLMessage.ZeroCoding (setZeroCodingFlag, zeroCodeDecode, zeroCodeEncode)
import qualified Viewer.ChildRegionState as CRS  -- [SEED404] C2 tp_dest_retire
import Viewer.CommandSurface
import Viewer.Ellie
import Viewer.Ellie.CliOAuth
import Viewer.Ellie.Config
import Viewer.Ellie.OpenAI
import Viewer.Ellie.Types
import Viewer.SmallFileWriter (PendingRead(NotPending), swPending)
import Viewer.GUI.AreaSearch (newAreaSearchState)
import Viewer.GUI.AvatarEditor (newAvatarEditorState, renderAvatarEditor)
import Viewer.UIFFI (getInputBuf, getWorkAreaTop, setInputBuf)
import Viewer.Win32 (workFractionRect)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.GUI.WorldMap as WM   -- G5: the map's search timeout + canvas
import Viewer.GUI.PanelState
  ( DockLayout(..)
  , DockSlot(..)
  , FriendInfo(..)
  , PanelPlacementRequest(..)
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
  , RegionPick(..)
  , didYouMeanLine
  , pickRegionByName
  , NearbyAvatar(..)
  , PayDialogData(..)
  , PickedObject(..)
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
  , loadPanelState
  , guiApplyCofSnapshot
  , guiApplyPayPrice
  , guiClosePayDialog
  , guiMarkWorn
  , guiTogglePanel
  , worldMapShowAt
  , newGUIStateWith
  , newInventoryState
  , panelNameFromToggleId
  , saveDockLayout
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
  , applyDock
  , dockBand
  , dockNamedPanel
  , dockSlotRect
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
import Viewer.GUI.MessageWiring (wireChat, wireChatterBoxInvitation, wireInstantMessage)
import Viewer.GUI.EventHandlers (ViewerActions(..), handleUIEvents, openPayDialog, openPayDialogWith, payPriceTick)
import Viewer.PayPrice (decodePayPriceReply)
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.GUI.WidgetIds as WidgetIds
import qualified Viewer.LandmarkAsset as LA
import Viewer.GUI.StatusBar (workTopDeferLimit)
import Viewer.GUI.UnifiedSearch (renderUnifiedSearch, searchSplitterId)
import Viewer.GUI.PeopleSearch (withPeopleSplitter, peopleSplitterId, peopleDetailDrag)
import Viewer.InventoryModel
import Viewer.GUI.RLVPanel (renderRLVPanel)
import Viewer.LaunchDisposition
import Viewer.Login (LoginCredentials(..), LoginError(..), buildLoginParams, buildLoginParamsWith, effectiveStartLocation, loginCredentialsAfterSuccess, loginMfaPrompt, loginRetryCredentials, renderLoginFailure)
import Viewer.LoginMfa
import qualified System.Directory as Dir
import qualified Data.Time.Clock as Clock
import Viewer.LoginMachine (fallbackMachineIdentity)
import Viewer.LaunchManifest (redactLaunchManifestEnv, maskAvatarId, maskGroupId, animStateKeysLine, storeOrphanUuidField, logLineHasKey)
import Viewer.ParcelMusicCore (ParcelGeneral(..), parcelGeneralUnknown, generalSummary)
import Viewer.LoginMenu
import Viewer.LoginProviderTiles
import Viewer.LoginProfiles
import qualified Viewer.Dpapi as Dpapi
import Viewer.PreSession (LoginMenuShot(..), importOfferAtChooserStart, parseLoginMenuShot)
import Viewer.RLVState (newRLVStateData)
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit
  ( UdpConfig(..)
  , handlePacket
  , newUdpConfig
  , parseUpdateCreateInventoryItem
  , sendTeleportLureRequest
  , sendTeleportOffer
  , createInventoryItemPacket
  , regionHandleRequestPacket
  , decodeRegionIDAndHandleReply
  , landmarkCreateBegin
  , landmarkCreateReplied
  , landmarkCreateExpired
  )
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
import Viewer.WndProc (makeWndProc, movementKeyAllowed, setKey, keyMoveLabel, takeOffDue)
import Viewer.Camera (defaultInput, LensShift(..), setProjLensShift, mat4Perspective, radians)
import Viewer.GUI.ViewRect (ViewRect(..), centralKnown, viewRectFor, lensShiftsFor, wedgeEdges, wedgeBand)
import Viewer.SceneCullFFI (extractFrustumPlanes)
import qualified Viewer.Camera as KeysCam (InputState(..))
import Foreign.Ptr (nullPtr)
import Viewer.AutoRun (wTapStep)
import Viewer.ParcelPoll (ParcelPollState(..), PollWhy(..), initialParcelPoll, parcelPollAfter, parcelPollDue)
import qualified Viewer.Frame.ProtectStage as PS
import qualified Viewer.Suite.Menu as SM
import qualified Viewer.Suite.Render as SR
import LLXml.XMLRPC (XmlRpcValue(..), lookupStruct, rpcString)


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
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- [SMALLFILE-WRITER] 2026-11-05: these cases save a file and read its bytes straight back (gui_state / dock_layout
  -- persistence round-trips), so the writer runs INLINE here (the opt-out = the old synchronous path). The async
  -- writer's own behaviour is checked by small-file-writer-selftest. Must be set before the first save.
  setEnv "OPENGIRL_SMALLFILE_ASYNC" "0"
  argv <- getArgs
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
  | "camera." `isPrefixOf` reason                = "CAMERA"   -- [CAM-CARRY] a camera rule regressed
  | "suite." `isPrefixOf` reason                 = "SUITE"    -- [SUITE] a --suite menu rule regressed
  | "tp_dest_retire." `isPrefixOf` reason        = "TP_DEST_RETIRE"  -- [SEED404] C2 retire-before-connect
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
  run "inventory"   (inventorySuite root)
  run "launch"      launchManifestSuite
  run "privmask"    (privacyMaskSuite root)
  run "login"       (loginMenuSuite root)
  run "tp_offer"    teleportOfferSuite
  run "tp_controls" teleportControlsSuite
  run "tp_dest_retire" (tpDestRetireSuite root)
  run "alpha_bug"   alphaBugSuite
  run "panels"      (panelSuite root)
  run "landmarks"   (landmarksSuite root)
  run "dock"        (dockSlotWidthSuite >> dockCornerDropSuite >> dockFloatDockSuite >> dockRedockSameSlotSuite >> gui6ChromeSuite >> panelsFloatKeepSuite >> drawRangeGuardSuite)
  run "dp_slice"    dpSliceSuite
  run "window_rect" windowRectSuite
  run "camera"      (cameraDblClickSuite root)
  run "splitters"   splittersSuite
  run "viewrect"    viewRectSuite
  run "suite"       (suiteMenuSuite root)
  case only of
    Nothing   -> putStrLn "PHASE01_GATE PASS ffi_stubs=PASS reducer=PASS registry=PASS ellie=PASS inventory=PASS launch_manifest=PASS login_menu=PASS tp_offer=PASS tp_controls=PASS alpha_bug=PASS panels=PASS viewers=0"
    Just name -> putStrLn ("PHASE01_GATE PARTIAL suite=" ++ name ++ " (filtered run -- NOT the whole gate)")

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
  ["engine_", "fcst_", "fcvis_", "feed_", "lod_", "mesh_", "occlusion_", "opj_", "refit_", "renderer_", "scene_", "skin_info_"]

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
  putStrLn "TP_DEST_RETIRE_GATE PASS order=retire<alive-flip<openUdpCircuit<phase3-connected neg=refused endpoint=3/3"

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
  -- 2026-10-28 (gate-green item 2): the owner's 09-27 GUI batch (e4f91fc89) moved these
  -- buttons to wrap-aware ButtonWrap and shortened the Friends labels to "Request TP" /
  -- "Offer TP" (Panels.hs renderFriend5); the IM buttons kept their labels but are
  -- ButtonWrap too.  The code is right and these expectations were old.  The group
  -- negatives below compared against the old Button form, so they could not fail.
  gateAssert "tp.controls.friends-request-visible"
    (ButtonWrap (fromIntegral (WidgetIds.friendTpRequest 0)) "Request TP##fr0" `elem` friendUI)
  gateAssert "tp.controls.friends-offer-visible"
    (ButtonWrap 9700 "Offer TP##fr0" `elem` friendUI)
  gateAssert "tp.controls.im-request-visible"
    (ButtonWrap (fromIntegral (WidgetIds.imTpRequest 0)) "Request Teleport" `elem` imUI)
  gateAssert "tp.controls.im-offer-visible"
    (ButtonWrap 8800 "Offer Teleport" `elem` imUI)

  requestsRef <- newIORef ([] :: [(LLUUID, LLUUID, String, String, Int)])
  offersRef <- newIORef ([] :: [(LLUUID, String)])
  let actions = ViewerActions
        { vaSendIM = \toAgent sessionId fromName message dialog ->
            modifyIORef' requestsRef ((toAgent, sessionId, fromName, message, dialog) :)
        , vaOfferTeleport = \toAgent fromName ->
            modifyIORef' offersRef ((toAgent, fromName) :)
        }
  handleUIEvents guiState actions "Gate" "Resident"
    [ ButtonClicked (fromIntegral (WidgetIds.friendTpRequest 0))
    , ButtonClicked 9700
    , ButtonClicked (fromIntegral (WidgetIds.imTpRequest 0))
    , ButtonClicked 8800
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
    (ButtonWrap (fromIntegral (WidgetIds.imTpRequest 0)) "Request Teleport" `notElem` groupUI)
  gateAssert "tp.controls.group-offer-hidden"
    (ButtonWrap 8800 "Offer Teleport" `notElem` groupUI)
  handleUIEvents groupState actions "Gate" "Resident"
    [ ButtonClicked (fromIntegral (WidgetIds.imTpRequest 0))
    , ButtonClicked 8800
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
    (null infixTps && infixSearch == ["Dore"] && infixPending == Just ("Dore", 128, 128, 30))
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
  -- "Sure? Remove"); click 2 on the same row removes. NEG: the unarmed label is plain "Remove".
  removedRef <- newIORef ([] :: [LLUUID])
  let rmActions = ViewerActions { vaRemoveFriend = \u -> modifyIORef' removedRef (u :) }
  gateAssert "friends.remove.unarmed-label" (ButtonWrap 9900 "Remove##fr0" `elem` friendUI)
  rmState <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsFriends rmState) (Map.singleton targetText friend)
  handleUIEvents rmState rmActions "Gate" "Resident" [ButtonClicked 9900]
  removed1 <- readIORef removedRef
  kept1 <- Map.member targetText <$> readIORef (gsFriends rmState)
  armedUI <- renderFriends rmState
  gateAssert "friends.remove.first-click-only-arms" (null removed1 && kept1)
  gateAssert "friends.remove.armed-label" (ButtonWrap 9900 "Sure? Remove##fr0" `elem` armedUI)
  handleUIEvents rmState rmActions "Gate" "Resident" [ButtonClicked 9900]
  removed2 <- readIORef removedRef
  kept2 <- Map.member targetText <$> readIORef (gsFriends rmState)
  gateAssert "friends.remove.second-click-removes" (removed2 == [target] && not kept2)
  putStrLn "FRIEND_REMOVE_GATE PASS click1=armed(kept) click2=removed label=Sure?"

-- lane-BUG alpha 2026-11-10, triage A1 + A2 (memory/lanes/lane-BUG_ALPHA_TRIAGE_2026-11-10.md).
-- A1: an IM draft lives in input 1100 + the conversation's slot in the key-ordered session map.
-- A new conversation with a LOWER key used to shift the draft into another person's box. The
-- move runs at the top of renderAllPanels, so this drives that real call site.
-- A2: World Map Search (18011) reads the box's LIVE text (18010), not only the text stored at
-- the last Enter. The gate's input buffers are test/Gate/ffi_stubs.c (16 slots, id mod 16), so
-- the engine half of both fixes (own buffers for 1100-1199 and 18010) is NOT checked here.
alphaBugSuite :: IO ()
alphaBugSuite = withFreshDirectory "alpha-bug" $ \_ -> do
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
      draft = "half-typed for High"
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  inventory <- newInventoryState
  let render = () <$ renderAllPanels gs (landmarksGateContext inventory)
      slots = (,) <$> getInputBuf 1100 <*> getInputBuf 1101
  writeIORef (gsIMSessions gs) (Map.singleton kHigh (session "Gate High"))
  render
  setInputBuf 1100 draft
  writeIORef (gsIMSessions gs) (Map.fromList [(kLow, session "Gate Low"), (kHigh, session "Gate High")])
  render
  moved <- slots
  gateAssert ("im.draft.follows-conversation: " ++ show moved) (moved == ("", draft))
  render
  stable <- slots
  gateAssert ("im.draft.stable-when-keys-unchanged: " ++ show stable) (stable == ("", draft))
  writeIORef (gsIMSessions gs) (Map.singleton kHigh (session "Gate High"))
  render
  back <- slots
  gateAssert ("im.draft.gone-slot-emptied: " ++ show back) (back == (draft, ""))
  putStrLn "IM_DRAFT_GATE PASS lower-key-insert=moved(1100->1101) unchanged=stable close=moved-back+emptied"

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
  personCmds <- renderPayDialog gs                 -- first frame: the box starts empty, so no Pay button yet
  cleared <- getInputBuf 17050
  setInputBuf 17050 "25"                           -- typed; Enter never pressed
  typedCmds <- renderPayDialog gs                  -- next frame: the button says what it sends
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
  _ <- renderPayDialog gs
  setInputBuf 17050 "500"
  atomicModifyIORef' (gsPayDialog gs) (\m -> (fmap (\d -> d { pdAmount = "500" }) m, ()))  -- what Enter saves
  _ <- renderPayDialog gs
  setInputBuf 17050 ""                             -- changed their mind: the box is cleared
  emptyCmds <- renderPayDialog gs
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
        _ <- renderPayDialog gs
        setInputBuf 17050 "500"
        drawn <- renderPayDialog gs                -- the button says L$500 ...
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
  staleR2 <- staleLabelRun (pure ())
  gateAssert ("pay.stale-label-sends-nothing: " ++ show staleR2) (staleLabelHolds staleR2)
  staleR1 <- staleLabelRun r1NoLabelCheck
  gateAssert ("pay.NEGCTL-stale-label-row-must-fail-on-r1-handler: " ++ show staleR1) (not (staleLabelHolds staleR1))
  putStrLn ("NEGCTL fault=pay-p6-r1-handler-no-label-check caught=True row=pay.stale-label-sends-nothing r2="
            ++ show staleR2 ++ " r1=" ++ show staleR1)
  openPayDialog gs payActions person "Ann Gate" True
  _ <- renderPayDialog gs
  payEvents [ButtonClicked 17012]
  paidQuick <- readIORef paidRef
  gateAssert ("pay.person-quick-slot: " ++ show (take 1 paidQuick)) (take 1 paidQuick == [(person, True, 50)])
  -- 4: an object; nothing to pay with until its reply. The reply = DefaultPayPrice 25, buttons [PAY_DEFAULT, PAY_HIDE, 50, 0]
  openPayDialog gs payActions jar "Tip Jar" False
  waitCmds <- renderPayDialog gs
  asked <- readIORef askedRef
  setInputBuf 17050 "40"                           -- even text in the engine box pays nothing while waiting
  _ <- renderPayDialog gs
  nW0 <- paidCount
  payEvents [ButtonClicked 17000, ButtonClicked 17010]
  nW1 <- paidCount
  setInputBuf 17050 ""
  gateAssert ("pay.object-asks-then-waits-no-box: " ++ show (asked, quick waitCmds, hasBox waitCmds, nW1 - nW0))
    (asked == [jar] && null (quick waitCmds) && not (hasBox waitCmds) && payLabel waitCmds == Nothing
      && says "Getting this object's pay amounts..." waitCmds && nW1 == nW0)
  foreignOk <- applyReply (replyFor otherJar 7 [3, 4, 5, 6])
  stillWait <- renderPayDialog gs
  gateAssert ("pay.foreign-reply-ignored: " ++ show (foreignOk, quick stillWait, hasBox stillWait))
    (not foreignOk && null (quick stillWait) && not (hasBox stillWait))
  appliedOk <- applyReply (replyFor jar 25 [-2, -1, 50, 0])
  jarCmds <- renderPayDialog gs
  jarBox <- getInputBuf 17050
  gateAssert ("pay.object-reply-buttons-and-default: " ++ show (appliedOk, quick jarCmds, jarBox, payLabel jarCmds))
    (appliedOk && quick jarCmds == ["L$1", "L$50"] && jarBox == "25" && hasBox jarCmds && payLabel jarCmds == payIs 25)
  payEvents [ButtonClicked 17000]                  -- untouched box: the object's default amount
  paidDefault <- readIORef paidRef
  openPayDialog gs payActions jar "Tip Jar" False
  _ <- applyReply (replyFor jar 25 [-2, -1, 50, 0])
  _ <- renderPayDialog gs
  payEvents [ButtonClicked 17011]                  -- slot 1 shown = the object's L$50
  paidSlot <- readIORef paidRef
  gateAssert ("pay.object-default-and-slot: " ++ show (take 2 paidSlot))
    (take 1 paidDefault == [(jar, False, 25)] && take 1 paidSlot == [(jar, False, 50)])
  -- 5 (P1): /pay 5 put 5 in the box; the reply's default 100 does not replace it
  openPayDialogWith gs payActions jar "Tip Jar" False "5"
  _ <- renderPayDialog gs
  _ <- applyReply (replyFor jar 100 [-2, -2, -2, -2])
  keptCmds <- renderPayDialog gs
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
        _ <- renderPayDialog gs
        _ <- reply (replyFor jar 25 [-2, -1, 50, 0])
        _ <- renderPayDialog gs
        setInputBuf 17050 "7"
        dupOk <- reply (replyFor jar 25 [-2, -1, 50, 0])
        dupCmds <- renderPayDialog gs
        dupBox <- getInputBuf 17050
        setInputBuf 17050 ""                       -- and a cleared box stays cleared on yet another copy
        dup2Ok <- reply (replyFor jar 25 [-2, -1, 50, 0])
        dup2Cmds <- renderPayDialog gs
        dup2Box <- getInputBuf 17050
        setInputBuf 17050 "7"
        _ <- renderPayDialog gs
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
        _ <- renderPayDialog gs
        t0 <- askedAt
        tick (t0 + 1)                              -- still within the timeout
        asked1 <- subtract base <$> quietAsks
        tick (t0 + 6)                              -- ONE more request
        asked2 <- subtract base <$> quietAsks
        t1 <- askedAt
        tick (t1 + 6)                              -- still nothing: give up
        tick (t1 + 60)                             -- and never ask again
        asked3 <- subtract base <$> quietAsks
        qCmds <- renderPayDialog gs
        lateOk <- applyReply (replyFor quietJar 25 [-2, -2, -2, -2])
        lCmds <- renderPayDialog gs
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
  hideCmds <- renderPayDialog gs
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
  _ <- renderPayDialog gs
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
        , "src/Viewer/GUI/MessageWiring.hs", "src/Audio/WorkerMain.hs", "src/Audio/Stream.hs" ]
      oldPrinters :: [String]
      oldPrinters =
        [ "Agent: \" ++ lcFirstName", "Agent: \" ++ uuidToString agentId", "COF folder: \" ++ uuidToString cofId"
        , "Agent ID:   \" ++ uuidToString", "myId=\" ++ uuidToString myId", "COF contents: \" ++ uuidToString"
        , "take 8 (uuidToString groupId)", "take 8 (uuidToString gid)", "++ uuidToString groupId"
        , "take 8 sessionId", "take 8 groupIdStr", "\" ++ show gname"
        , ": \" ++ url", "++ nextURI", "++ psURL ps", "Redirect -> \" ++ newUrl"
        , "Music=\" ++ show musicURL", "music=\" ++ show musicURL" ]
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
  putStrLn ("PRIVACY_MASK keys=" ++ show (length keys) ++ " printers=PASS negctl=PASS sites=10 PASS"
            ++ " own/group/stream files=" ++ show (length srcs5) ++ " PASS")
  where
    uuidStr k = maybe k uuidToString (uuidFromString k)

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
    (all (`elem` renderedIds) tileIds)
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
  let ellieOptionalNote = "Ellie is optional: see the README to set her up."
      noteCount witness = length (filter (ellieOptionalNote `isPrefixOf`) (tails witness))
      readyRuntimeWitness = show (renderPreSession (Right InteractiveMenu)
        menuModel { lmOAuthRuntime = gateKeyring OAuthRuntimeReady })
  gateAssert "missing Ellie runtime was not shown as unavailable with ONE optional note"
    ("ChatGPT OAuth - unavailable" `isInfixOf` missingRuntimeWitness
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
  let bannerModel = withLoginFailure "Sorry! We couldn't log you in."
        (initialLoginMenuModel 1920 1080 0 (Right validStore)
          (Left (CredentialLegacyNotFound [])) (gateKeyring OAuthRuntimeReady))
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
    ("Check the password and try again." `isInfixOf` refusedEditor
      && "Leaving it blank retries the one that was refused." `isInfixOf` refusedEditor)
  gateAssert "unreadable-password editor shows refused-password hints"
    ("be read by this Windows user. Type it again." `isInfixOf` unreadableEditor
      && "Type the password again." `isInfixOf` unreadableEditor
      && not ("Check the password and try again." `isInfixOf` unreadableEditor)
      && not ("Leaving it blank" `isInfixOf` unreadableEditor))
  gateAssert "editor still calls the saved password unencrypted"
    ("locked to your Windows account." `isInfixOf` refusedEditor
      && not ("unencrypted" `isInfixOf` refusedEditor)
      && not ("unencrypted" `isInfixOf` unreadableEditor))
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
      && isLeft (parseLoginMenuShot ["--login-menu-replay-shot", "live"]))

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
      bgs = [ (0, [hexC 0xF7EAF1]), (1, [hexC 0xF1CA95, darker 0.9 (hexC 0xF1CA95)])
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
    ([ lbl | Button bid lbl <- cmdsHist, bid == fromIntegral WidgetIds.tpHistTeleport ] == ["Teleport"]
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
  writeIORef (invWornState inventory)
    (markWornPending inventoryIndex wornItem emptyWornState)
  writeIORef (invRecentItems inventory) (Seq.singleton recentItem)
  -- Landmarks C1: Ellie's places are the account's Landmarks folder. The fixture tree is
  -- kept OUT of invNodes so the inventory-query oracles above are unchanged.
  writeIORef (gsServerLandmarks guiState) (serverLandmarksFrom "gate-lm-root" gateLandmarkNodes)
  writeIORef (gsOldLocalBookmarks guiState) []
  writeIORef (gsFavorites guiState) []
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

ellieSuite :: FilePath -> IO ()
ellieSuite root = do
  let fullJSON = describeRegistryJSON
      providerJSON = describeProviderRegistryJSON
      excluded =
        [ "outfit.wear", "outfit.save", "item.wear", "item.takeoff"
        , "ui.prefs.set", "avatar.sit"
        , "avatar.stand", "avatar.fly", "avatar.hover"
        ]
  gateAssert "provider projection aliases full registry" (providerJSON /= fullJSON)
  gateAssert "provider projection lost tp.home" ("tp.home" `BSC.isInfixOf` providerJSON)
  gateAssert "provider projection lost tp.landmark"
    ("tp.landmark" `BSC.isInfixOf` providerJSON)
  gateAssert "provider projection lost tp.region"
    ("tp.region" `BSC.isInfixOf` providerJSON)
  forM_
    [ "inv.search", "inv.worn", "inv.recent", "outfit.list"
    , "landmark.list", "region.population", "nearby.avatars", "parcel.music"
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
  -- [KEYS5] the REAL window procedure with posted keys (renderer not ready = no text focus, as above).
  keysInp <- newIORef defaultInput
  keysFlying <- newIORef False
  keysProc <- do
    rReady <- newIORef False
    keysRunning <- newIORef True
    keysTimer <- newIORef (0, 1000000)
    udp <- newIORef Nothing
    pick <- newIORef Nothing
    cam <- newIORef (error "gate: the KEYS5 rows never read the camera")
    gui <- newIORef (Just gsE)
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
    pure (makeWndProc rReady keysRunning keysInp udp pick cam keysTimer gui keysFlying rPick rStart rFirst lFirst
                      lastW runMode dblPick bDump oDump rPaused rStep fAdv False)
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
  submitEllieText confirmState "take us home"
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
  submitEllieText landmarkState "take me to gate home"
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
  submitEllieText regionState "take us to gate region"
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
  submitEllieText queryState "who is nearby"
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
  submitEllieText musicState "where's the music"
  musicCompleted <- waitEllieIdle (ghSurface musicHarness) musicState
  gateAssert "music-state query did not complete" musicCompleted
  musicAnswer <- readIORef (ellieResult musicState)
  musicCalls <- readIORef (ellieCalls musicState)
  musicPanels <- readIORef (gsPanelOpen (ghState musicHarness))
  gateAssert "music-state answer did not match real state"
    (musicAnswer == "Parcel music is playing from https://gate.example/music right now.")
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
  submitEllieText repeatedState "who is nearby"
  repeatedCompleted <- waitEllieIdle (ghSurface repeatedQueryHarness) repeatedState
  gateAssert "repeated query cap did not settle" repeatedCompleted
  repeatedCount <- readIORef repeatedCalls
  repeatedResult <- readIORef (ellieResult repeatedState)
  gateAssert "repeated query did not stop after eight bounded follow-ups"
    (repeatedCount == 9)
  gateAssert "repeated query did not fail closed at the batch limit"
    ("8-query limit" `T.isInfixOf` repeatedResult)

  throwingHarness <- newGateHarness
  let throwingState = gsEllie (ghState throwingHarness)
      throwingProvider = CompletionProvider $ \_ ->
        throwIO (GateFailure "adversarial provider exception")
  installCompletionProvider throwingState throwingProvider
  submitEllieText throwingState "what's going on"
  throwingCompleted <- waitEllieIdle (ghSurface throwingHarness) throwingState
  gateAssert "throwing provider stranded request" throwingCompleted
  throwingBusy <- readIORef (ellieInFlight throwingState)
  throwingResult <- readIORef (ellieResult throwingState)
  throwingIntents <- readIORef (ghIntents throwingHarness)
  gateAssert "throwing provider left in-flight state" (not throwingBusy)
  gateAssert "throwing provider was not converted to transport failure"
    ("threw an exception" `T.isInfixOf` throwingResult)
  gateAssert "throwing provider emitted intent" (null throwingIntents)

  doubleHarness <- newGateHarness
  let doubleState = gsEllie (ghState doubleHarness)
      delayedProvider = CompletionProvider $ \_ -> do
        threadDelay 100000
        pure (Right (ReplyText Neutral "The first turn completed."))
  installCompletionProvider doubleState delayedProvider
  submitEllieText doubleState "first owner turn"
  submitEllieText doubleState "rejected second owner turn"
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
  submitEllieText generationState "take us home"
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
    ("stale ellie completion discarded" `T.isInfixOf` T.toCaseFold generationResult)
  gateAssert "stale generation retained proposal" (generationPending == Nothing)
  gateAssert "stale generation executed registry action" (null generationIntents)

  staleHarness <- newGateHarness
  let staleState = gsEllie (ghState staleHarness)
  installCompletionProvider staleState scriptedCompletionProvider
  submitEllieText staleState "take us home"
  stalePreviewCompleted <- waitEllieIdle (ghSurface staleHarness) staleState
  gateAssert "immediate teleport setup did not complete" stalePreviewCompleted
  immediatePending <- readIORef (elliePending staleState)
  immediateIntents <- readIORef (ghIntents staleHarness)
  gateAssert "immediate teleport retained a confirmation preview"
    (immediatePending == Nothing)
  gateAssert "immediate teleport did not emit its intent"
    (immediateIntents == [TeleportHomeIntent])
  submitEllieText staleState "weather in pittsburgh"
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
  submitEllieText personaState "weather in pittsburgh"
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
  submitEllieText inWorldWeatherState "where is the Weather Machine nearby"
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
  submitEllieText weatheredState "where is the weathered stone"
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
  submitEllieText weatherBoundaryState "where is Weather"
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
    submitEllieText tokenState "take us home"
    attempts <- readIORef (ellieNetworkAttempts tokenState)
    result <- readIORef (ellieResult tokenState)
    tokenIntents <- readIORef (ghIntents tokenHarness)
    -- "Loud" = the owner-visible no-provider message (Viewer.Ellie.submissionProvider, its
    -- last branch): it names the config file and says nothing was sent. Both of its phrases.
    gateAssert "unset token was not loud: no \"no usable provider\""
      ("no usable provider" `T.isInfixOf` T.toCaseFold result)
    gateAssert "unset token was not loud: no \"zero provider attempts\""
      ("zero provider attempts" `T.isInfixOf` T.toCaseFold result)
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
          , epeSetupScript = "setup_ellie_claude.bat", epeRuntimeReady = True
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
          submitEllieText headerState "hello"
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
    (decodeCliBridgeResponse oauthSuccess == Right
      (ReplyCommand Proposal "I can take us home."
        (Just (ProposedCommand "tp.home" []))))
  gateAssert "Codex OAuth policy rejection did not fail closed"
    (case decodeCliBridgeResponse oauthPolicyFailure of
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
    result <- complete provider completionRequest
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
    result <- complete provider completionRequest
    gateAssert "http-client responseTimeout did not fire" (result == Left ProviderTimeout)

  mapM_ removeFile
    [configPath, oauthConfigPath, oauthInvalidPath, oauthDeadKnobPath]
  putStrLn "ELLIE_PROVIDER config=STRICT api_key=PASS codex_oauth=PASS persona=IN_GAME_ONLY wire=PASS response_timeout=PASS store=False"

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
          (openNames == Set.fromList ["Chat", "DockManager", "StatsBar"])
        gateAssert "ui.layout.preset emitted intent" (null intents)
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
  gateAssert ("viewrect.bar.hide-button: " ++ show shown0) ((7061, "Hide") `elem` shown0 && (7020, "Chat") `elem` shown0)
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
  --   windows 49 = the `window` specs: 38 dockable + 9 utilityNoDock (DockManager, Emoji,
  --     QuickActions, GameMenu, Camera, Avatars, CollisionCamera, EllieControls,
  --     AdvancedGraphics) + 2 panelSubmitNoDock (RLV, AvatarEditor).  Was 45.
  --   dockable 38: unchanged and right.
  gateAssert ("migration toggle count (actual " ++ show (length PanelSpec.togglePanelSpecs) ++ ", expected 50)") (length PanelSpec.togglePanelSpecs == 50)
  gateAssert ("window count (actual " ++ show (length PanelSpec.windowPanelSpecs) ++ ", expected 49)") (length PanelSpec.windowPanelSpecs == 49)
  gateAssert ("dockable renderer count (actual " ++ show (length PanelSpec.dockablePanelSpecs) ++ ", expected 38)") (length PanelSpec.dockablePanelSpecs == 38)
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
  gateAssert ("manifest union count (actual " ++ show (length PanelSpec.panelSpecs) ++ ", expected 91)") (length PanelSpec.panelSpecs == 91)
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
    gateAssert ("renderer does not consume manifest row: " ++ name)
      (any (`isInfixOf` renderedSources) [commandNeedle, dynamicNeedle, closeNeedle])
  panelSubmit <- readFile (root </> "src" </> "Viewer" </> "Frame" </> "PanelSubmit.hs")
  gateAssert "RLV PanelSubmit owner drift"
    ("isOpen' \"RLV\"" `isInfixOf` panelSubmit && "renderRLVPanel" `isInfixOf` panelSubmit)
  gateAssert "AvatarEditor PanelSubmit owner drift"
    ("isOpen' \"AvatarEditor\"" `isInfixOf` panelSubmit && "renderAvatarEditor" `isInfixOf` panelSubmit)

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
        "AvatarEditor" -> newAvatarEditorState >>= renderAvatarEditor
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
  [OAuthProviderState provider status False | provider <- [minBound .. maxBound]]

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
