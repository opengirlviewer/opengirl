{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Launch splash screen — replaces the BLACK WINDOW during startup.
--
-- WHY A SEPARATE WINDOW ON A SEPARATE THREAD
-- ------------------------------------------
-- The startup order in OpenGirl.hs main is:
--
--   main → (worker-mode dispatch) → setDpiAwareness → LOGIN (network, seconds)
--        → createWindow → showWindow SW_SHOWMAXIMIZED   <-- black window appears
--        → readMVar capsMVar (blocks on network)
--        → rendererInit (Vulkan + shaders + pipelines, seconds)
--        → terrain / water / logo / interest list
--        → frameLoop → first world frame
--
-- Two facts make an in-engine (ImGui/Vulkan) splash impossible for the early
-- phase: (1) there is no renderer at all until rendererInit, which is most of
-- the way through startup, and (2) the main thread makes long BLOCKING calls
-- (readMVar on the caps fetch, rendererInit) without pumping the message queue,
-- so anything driven from the main thread would freeze — Windows would mark the
-- window unresponsive and ghost it.
--
-- So the splash is its own WS_POPUP window driven by its own 'forkOS' thread
-- with its own message pump and GDI painting. It is completely independent of
-- the main window and the renderer, which means it can be up before login and
-- animate smoothly through every blocking phase. This works because
-- @renderer_init@ is imported as a *safe* FFI call (Renderer/FFI.hs), so it
-- releases the capability and other Haskell threads keep running during Vulkan
-- init.
--
-- The splash window is topmost + NOACTIVATE, so it covers the black main window
-- without stealing focus from it. At the first world frame 'splashFinish'
-- snaps the bar to 100% and tears the window down, revealing the live world.
--
-- EXTENSION POINT (launch menu — noted, deliberately NOT built)
-- ------------------------------------------------------------
-- Everything below the artwork is drawn by 'paintDynamic' into a reserved band
-- at the bottom of the window ('layoutOf' returns that band's geometry). A
-- launch menu attaches by (a) giving the splash thread an input path — it
-- already owns a real HWND with a real message pump, so WM_LBUTTONDOWN /
-- WM_MOUSEMOVE just need cases in 'splashWndProc' — and (b) swapping
-- 'paintDynamic' for a view that draws buttons in that same band. The window,
-- thread, message pump, double-buffered surface, font cache and image compositing
-- are all reusable as-is; only the band's contents and hit-testing are new. The
-- splash would then hold until the user picks an action instead of closing at
-- first frame.
module Viewer.Splash
  ( SplashStage(..)
  , splashStart
  , splashAttach
  , splashWorldWindow
  , splashSetWindowed
  , splashStage
  , splashStageFraction
  , splashFinish
    -- * Teleport reuse
    --
    -- The teleport loading screen is the SAME window, thread, artwork and
    -- bar/dots treatment as the launch splash — only the stage table differs.
    -- The splash thread lives for the whole process and simply hides its window
    -- between phases, so a teleport re-shows it instead of building a second
    -- path. (Owner 2026-08-12: "probably the same exact logic — just on a new
    -- region handshake".)
  , TeleportStage(..)
  , splashBeginTeleport
  , splashTeleportStage
  , splashTeleportFraction
  , splashTeleportActive
  , splashCoversWorld
  , splashFlagsForTest
  , splashThreadGone
  , splashTeleportError
    -- * TPMIN: the teleport screen's minimum time, fill, skip (Viewer.TeleportSplashPolicy decides)
  , splashTpMinOn
  , splashTeleportSetFill
  , splashTeleportShowHint
  , splashTeleportNoteKey
  , splashTeleportSkipRequested
  , splashTeleportSetName
    -- * The render thread's copy of the teleport screen (A16: never black if this thread stalls)
  , splashTeleportTargetNow
  , splashTeleportLoadingCmds
    -- * (b) the teleport PICTURE on the render thread's ImGui path (Envy ruling 2026-11-08)
  , splashTpImGuiOn
  , splashTpWorkerStart
  , splashTpSetScreen
  , splashTpTakeReady
  , TpReady(..)
  , splashTeleportPictureCmds
  , splashTeleportOverlayNow
    -- * The world window's own loading paint (owner rule 2026-09-29)
  , splashWorldPaint
  , splashWorldPresenting
  ) where

import Control.Concurrent (forkOS, forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (SomeException, catch, try, evaluate)
import Control.Monad (when, unless, forM_, void)
import Data.IORef
import Data.Maybe (isJust, fromMaybe)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.Types as AT
-- Data.Bits / Data.Int / Data.Word are re-exported by Foreign; importing them
-- separately is redundant (-Wunused-imports). Foreign also exports a (deprecated) IO-only
-- `void`; Control.Monad's is the one used here.
import Foreign hiding (void)
import Foreign.C
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout, withFile, IOMode(ReadMode), hGetContents')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Vector.Storable as VS
import qualified Data.Text as T

import Codec.Picture (readImage, convertRGBA8, imageWidth, imageHeight, imageData)

import Viewer.UITypes (UICmd(..))
import Viewer.TeleportSplashPolicy
  ( tpStageRescale, TpFit(..), tpPictureFit, tpPickNext, TpOverlay(..), tpOverlayLayout )

import Viewer.Win32
  ( HWND, MSG, UINT, WPARAM, LPARAM, LRESULT
  , mkWndProc, getModuleHandle, loadCursor, registerClassEx
  , createWindowEx, showWindow
  , peekMessage, translateMessage, dispatchMessage, defWindowProc
  , withWideString
  )

-- ================================================================
-- Palette + layout constants — sampled directly from the owner's mockup
-- docs/OpenGirl_Loading_mockup_20260812.jpg (1024x1536).
-- ================================================================

-- | Bar outline / "LOADING" text / percentage text. Sampled #00A5E9.
turquoise :: Word32
turquoise = rgb 0x00 0xA5 0xE9

-- | Progress fill. Sampled #FEAEC9 (dominant colour of the filled region).
pinkFill :: Word32
pinkFill = rgb 0xFE 0xAE 0xC9

-- | Terminal teleport error text/border.
errorRed :: Word32
errorRed = rgb 0xB0 0x18 0x32

-- | The artwork's OWN background. The mockup is white inside the image canvas,
-- so the "LOADING" band and the bar interior are cleared to this.
white :: Word32
white = rgb 0xFF 0xFF 0xFF

-- | Pillarbox. Owner revision 2026-08-12: the original teleport screen
-- pillarboxed the logo — image at its native aspect, BLACK filling the sides —
-- and that is the look he wants kept. So everything OUTSIDE the artwork rect is
-- black, on both the launch and the teleport variant (they share this painter).
--
-- The image is never stretched or cropped to hide the bars: 'layoutOf' fits by
-- height or width, whichever preserves aspect, and the leftover is this colour.
pillarbox :: Word32
pillarbox = rgb 0x00 0x00 0x00

-- MOCKUP GEOMETRY — the loading elements live INSIDE the artwork canvas.
--
-- Measured 2026-08-12 (owner revision): assets/opengirl_logo.png is 1024x1536
-- with its content box at y=38..1282, i.e. the art stops at 83.5% of its own
-- height and the rest of the PNG is whitespace. The mockup is that SAME
-- 1024x1536 canvas with an identical content box origin — it just extends to
-- 95.1% because the "LOADING" line and the bar are drawn INTO the artwork's own
-- bottom whitespace.
--
-- So the composition is: scale the artwork to fill the window, then place the
-- text and bar as fractions OF THE ARTWORK RECT. (The first cut reserved a
-- separate band *below* the image, which shrank it and pushed it up — the
-- owner's "logo sits too high".)
--
-- Fractions of the artwork canvas, straight off the mockup:
--   "LOADING..."  top y=1349/1536, cap size 42/1536
--   bar outline   y=1396/1536, height 60/1536, x=99/1024, width 821/1024
--   outline       4px on the 1536-tall canvas
mockTextTopF, mockTextPxF, mockBarTopF, mockBarHF :: Float
mockBarXF, mockBarWF, mockOutlineF :: Float
mockTextTopF = 1349 / 1536
mockTextPxF  =   42 / 1536
mockBarTopF  = 1396 / 1536
mockBarHF    =   60 / 1536
mockBarXF    =   99 / 1024
mockBarWF    =  821 / 1024
-- Owner revision 2026-08-12 (3/4): THICKER turquoise outline (was 4/1536).
mockOutlineF =   11 / 1536

-- | Owner revision (1/4): clear separation between the "LOADING" line and the
-- bar — the first cut let the text sit on the bar's top edge.
mockTextGapF :: Float
mockTextGapF = 30 / 1536

-- | Owner revision (2/4, dialled back): corner RADIUS as a fraction of bar
-- height. The first cut used ~0.43 of the height, which read as "almost an oval"
-- — he wants a RECTANGLE with gently rounded corners, 15-25%.
-- (GDI takes the full ellipse axis, so the radius is doubled at the call site.)
barCornerRadiusF :: Float
barCornerRadiusF = 0.20

-- | Owner revision (4/4, dialled back): "one notch above the original, not
-- decorative". Segoe Script read as too fancy; Trebuchet MS is a clean humanist
-- sans — friendlier than the original Segoe UI without being decorative.
loadingFace, percentFace :: String
loadingFace = "Trebuchet MS"
percentFace = "Trebuchet MS"

-- | Dot animation cadence: one step every ~400 ms at the ~33 ms tick.
dotStepTicks :: Int
dotStepTicks = 12

tickMicros :: Int
tickMicros = 33000

-- | About five seconds at the splash thread's 33 ms cadence: long enough to
-- read a region-full sentence, bounded so input returns to the origin.
teleportErrorHoldTicks :: Int
teleportErrorHoldTicks = 152

-- ================================================================
-- Load stages — REAL milestones, each with a weight. No synthetic motion:
-- the bar's target only ever moves when one of these actually completes.
-- ================================================================

data SplashStage
  = StageBoot           -- ^ splash up; process alive
  | StageLogin          -- ^ login request sent to the grid
  | StageLoginDone      -- ^ login succeeded (agent id + sim connection)
  | StageCaches         -- ^ texture / mesh caches opened
  | StageWindow         -- ^ main world window created
  | StageCaps           -- ^ seed capabilities resolved
  | StageCircuit        -- ^ UDP circuit up (CompleteAgentMovement)
  | StageInventory      -- ^ inventory skeleton / COF read
  | StageVulkanInit     -- ^ Vulkan device init starting
  | StageRendererReady  -- ^ renderer + shaders + pipelines up
  | StageTerrain        -- ^ terrain material built
  | StageWater          -- ^ water plane built
  | StageAssets         -- ^ UI/logo textures uploaded
  | StageInterestList   -- ^ interest list reset issued
  | StageInterestListDone -- ^ interest list reset answered, or its deadline passed
  | StageSceneData      -- ^ first scene objects arrived from the sim
  | StageFirstFrame     -- ^ first world frame presented
  deriving (Eq, Show)

-- | Cumulative progress at the completion of each stage. Weights are roughly
-- proportional to observed wall-clock cost: login and Vulkan init dominate.
-- Weights follow the ACTUAL execution order in OpenGirl.hs main:
--   setDpiAwareness → login → caches → CompleteAgentMovement → caps →
--   viewer state → createWindow → rendererInit → terrain → water → assets →
--   interest list → first objects → first frame
--
-- Owner 09-26: "the bar sits at 47 % for ~90 % of the load". The interest-list reset is one HTTP round trip that
-- the sim answers after ~30-60 s, now cut at a 10 s deadline (STARTPUMP), and it was a single point on the bar.
-- Measured 2026-09-30 (BoxName, kF2): launch -> first frame 17.9 s, of which the IL wait is 10.0 s; BoxName
-- c2W1 (09-29): first frame 17.1 s with the same 10 s deadline. So the IL wait now owns 0.32 -> 0.62 of the bar,
-- and 'splashStageFraction' fills that band in proportion to the deadline while it waits.
stageProgress :: SplashStage -> Float
stageProgress s = case s of
  StageBoot          -> 0.02   -- main:  splashStart
  StageLogin         -> 0.05   -- main:  "Logging in as ..."
  StageLoginDone     -> 0.14   -- main:  login returned (sc, caps0)
  StageCaches        -> 0.18   -- main:  texture/mesh/gltf caches open
  StageCircuit       -> 0.22   -- main:  CompleteAgentMovement sent
  StageWindow        -> 0.26   -- main:  world window created
  StageCaps          -> 0.30   -- main:  seed caps resolved
  StageInterestList  -> 0.32   -- main:  interest list reset issued
  StageInterestListDone -> 0.62 -- main: reset answered or its 10 s deadline passed
  StageInventory     -> 0.66   -- main:  inventory skeleton read
  StageVulkanInit    -> 0.69   -- main:  rendererInit entered
  StageRendererReady -> 0.84   -- main:  renderer + shaders + pipelines up
  StageTerrain       -> 0.87   -- main:  terrain material built
  StageWater         -> 0.89   -- main:  water plane built
  StageAssets        -> 0.91   -- main:  UI/logo textures uploaded
  StageSceneData     -> 0.96   -- frame: first scene objects present
  StageFirstFrame    -> 1.00   -- frame: first world frame presented

-- | Teleport milestones. Same bar, same dots, same artwork — the region-change
-- handshake instead of process startup. Anchored on the real TP pipeline in
-- TeleportHandler.hs (Phase 1..3, caps, interest list) plus the destination
-- object arrival that the existing loadingLoop already gates on.
data TeleportStage
  = TPStart           -- ^ region-change handshake begins
  | TPThreadsStopped  -- ^ Phase 1: worker threads stopped
  | TPCachesCleared   -- ^ Phase 2: caches cleared for the new region
  | TPReconnecting    -- ^ Phase 3: opening the new circuit
  | TPConnected       -- ^ Phase 3: connected, recv thread up
  | TPCapsApplied     -- ^ destination region caps applied
  | TPInterestList    -- ^ interest list reset issued
  | TPILDone          -- ^ interest list acked (or timed out)
  | TPFirstObjects    -- ^ destination objects arriving
  | TPSettled         -- ^ destination's first settled frame
  deriving (Eq, Show)

teleportProgress :: TeleportStage -> Float
teleportProgress s = case s of
  TPStart          -> 0.04
  TPThreadsStopped -> 0.12
  TPCachesCleared  -> 0.22
  TPReconnecting   -> 0.34
  TPConnected      -> 0.48
  TPCapsApplied    -> 0.60
  TPInterestList   -> 0.68
  TPILDone         -> 0.76
  TPFirstObjects   -> 0.90
  TPSettled        -> 1.00

-- ================================================================
-- Global splash state
-- ================================================================

{-# NOINLINE gStarted #-}
gStarted :: IORef Bool
gStarted = unsafePerformIO (newIORef False)

-- | True while the splash thread is alive. The thread lives for the whole
-- process so a teleport can re-show the window without re-registering the
-- window class or restarting the thread.
{-# NOINLINE gRunning #-}
gRunning :: IORef Bool
gRunning = unsafePerformIO (newIORef False)

-- | Whether the splash window should currently be on screen.
{-# NOINLINE gVisible #-}
gVisible :: IORef Bool
gVisible = unsafePerformIO (newIORef False)

-- | Set by 'splashFinish'; the thread paints 100%, holds, then HIDES the window
-- (it does not tear the thread down — a teleport reuses it).
{-# NOINLINE gFinish #-}
gFinish :: IORef Bool
gFinish = unsafePerformIO (newIORef False)

-- | True while a teleport is using the splash (diagnostics / callers that need
-- to know the loading screen is owned by the TP path).
{-# NOINLINE gTeleport #-}
gTeleport :: IORef Bool
gTeleport = unsafePerformIO (newIORef False)

-- | Terminal TP failure text. When present the dynamic loading band becomes an
-- error view and the splash thread returns control to the origin after a
-- bounded hold.
{-# NOINLINE gTeleportError #-}
gTeleportError :: IORef (Maybe String)
gTeleportError = unsafePerformIO (newIORef Nothing)

{-# NOINLINE gTeleportErrorTicks #-}
gTeleportErrorTicks :: IORef Int
gTeleportErrorTicks = unsafePerformIO (newIORef 0)

-- | [TPMIN] DEFAULT-ON (Envy GO note 3). @OPENGIRL_TP_MINTIME=0@ = the old teleport stage table and the
-- old handover (OpenGirl.hs), exactly as before. One switch for Splash and OpenGirl; OpenGirl forces it
-- once at startup on its own thread (the [TP-MIN] switch line), before any teleport can read it here.
{-# NOINLINE splashTpMinOn #-}
splashTpMinOn :: Bool
splashTpMinOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_TP_MINTIME")

-- | (b) (Envy ruling 2026-11-08): teleports draw their screen (picture, else the launch art) on the RENDER
-- thread's ImGui path, phase 1 and phase 2; the GDI splash window is never shown on a teleport (the launch
-- splash is unchanged). DEFAULT-ON; OPENGIRL_TP_IMGUI=0 = the GDI window on teleports again (opt-out).
{-# NOINLINE splashTpImGuiOn #-}
splashTpImGuiOn :: Bool
splashTpImGuiOn = splashTpMinOn && unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_TP_IMGUI")

-- | (b) The teleport screen is up and drawn by the render thread (never the GDI window).
{-# NOINLINE gTpUp #-}
gTpUp :: IORef Bool
gTpUp = unsafePerformIO (newIORef False)

-- | [TPMIN] The skip hint is on screen (the handover shows it once the floor has passed).
{-# NOINLINE gTpHint #-}
gTpHint :: IORef Bool
gTpHint = unsafePerformIO (newIORef False)

-- | [TPMIN] A key went down while the hint was on screen.
{-# NOINLINE gTpSkip #-}
gTpSkip :: IORef Bool
gTpSkip = unsafePerformIO (newIORef False)

-- | [TPMIN] The old stage table's values, mapped onto the TPMIN line (first objects 0.90 -> 0.55).
tpStageValue :: Float -> Float
tpStageValue p = if splashTpMinOn then tpStageRescale p else p

-- | Tracks whether the OS window is currently shown, so the loop can act on the
-- hidden→visible edge (launch, then once per teleport).
{-# NOINLINE gWindowShown #-}
gWindowShown :: IORef Bool
gWindowShown = unsafePerformIO (newIORef False)

-- | Real progress: only moves on a real milestone.
{-# NOINLINE gTarget #-}
gTarget :: IORef Float
gTarget = unsafePerformIO (newIORef 0)

-- | Displayed progress, eased toward 'gTarget'. Never exceeds it.
{-# NOINLINE gShown #-}
gShown :: IORef Float
gShown = unsafePerformIO (newIORef 0)

-- | Main world window, once it exists — the splash matches its rect so it
-- covers correctly in BOTH window arms (maximized master / WS_POPUP flip).
{-# NOINLINE gMainHwnd #-}
gMainHwnd :: IORef HWND
gMainHwnd = unsafePerformIO (newIORef nullPtr)

{-# NOINLINE gSplashHwnd #-}
gSplashHwnd :: IORef HWND
gSplashHwnd = unsafePerformIO (newIORef nullPtr)

-- | Owner 09-27: "the loading screen should be windowed when the viewer is in windowed mode". In
-- windowed mode the splash is NOT topmost (it would float over every other app) and does not start
-- over the whole work area: it starts at the engine's default windowed rect (80 % of the work area,
-- centred) and, once the world window exists, becomes an OWNED window of it -- always above the
-- viewer, never above other applications. Seeded from window_mode.txt at splashStart (the world
-- window does not exist yet); the viewer keeps it current via 'splashSetWindowed'.
{-# NOINLINE gWindowed #-}
gWindowed :: IORef Bool
gWindowed = unsafePerformIO (newIORef False)

-- | The owner handed to the splash so far (nullPtr = none).
{-# NOINLINE gOwner #-}
gOwner :: IORef HWND
gOwner = unsafePerformIO (newIORef nullPtr)

-- | The viewer reports its actual window mode (startup and every switch).
splashSetWindowed :: Bool -> IO ()
splashSetWindowed = writeIORef gWindowed

-- Double-buffer surface: (memDC, memBitmap, oldBitmap, width, height)
{-# NOINLINE gSurface #-}
gSurface :: IORef (Ptr (), Ptr (), Ptr (), Int, Int)
gSurface = unsafePerformIO (newIORef (nullPtr, nullPtr, nullPtr, 0, 0))

-- Artwork as top-down BGRA, composited over white: (w, h, pixels)
{-# NOINLINE gArt #-}
gArt :: IORef (Maybe (Int, Int, VS.Vector Word8))
gArt = unsafePerformIO (newIORef Nothing)

-- Cached fonts: (loadingFont, pctFont, errorBodyFont, sizeKey)
{-# NOINLINE gFonts #-}
gFonts :: IORef (Ptr (), Ptr (), Ptr (), Int)
gFonts = unsafePerformIO (newIORef (nullPtr, nullPtr, nullPtr, 0))

-- ================================================================
-- Public API
-- ================================================================

-- | Bring the splash up. Call as early as possible in main — after the
-- worker-mode dispatch (worker processes must never show a window) and after
-- 'setDpiAwareness' (so the splash and the world window agree on DPI).
--
-- Ships DEFAULT-ON. @OPENGIRL_SPLASH=0@ is an opt-OUT escape hatch only.
splashStart :: IO ()
splashStart = do
  already <- atomicModifyIORef' gStarted (\s -> (True, s))
  unless already $ do
    optOut <- lookupEnv "OPENGIRL_SPLASH"
    if optOut == Just "0"
      then putStrLn "[SPLASH] disabled (OPENGIRL_SPLASH=0)"
      else do
        writeIORef gRunning True
        writeIORef gVisible True
        writeIORef gTarget $! stageProgress StageBoot
        -- Windowed mode is known only from the saved setting this early (strict read: the viewer
        -- rewrites window_mode.txt later). Missing/unreadable = the existing fullscreen behaviour.
        savedWindowed <- (do s <- withFile "window_mode.txt" ReadMode hGetContents'
                             pure (words s == ["Windowed"]))
                         `catch` \(_ :: SomeException) -> pure False
        wl <- lookupEnv "OPENGIRL_WINDOWED_LOAD"
        -- Live launches load windowed (world window is created windowed; fullscreen applied at handover).
        writeIORef gWindowed (savedWindowed || wl `notElem` map Just ["0","false","False","FALSE","off"])
        _ <- forkOS $ splashThread `catch` \(e :: SomeException) -> splashThreadGone (show e)
        return ()

-- | The splash thread died of an error. Windows takes a thread's windows with it, so no picture hides the world any more.
-- [ESC-PICTURE] That flag goes first: left set, 'splashCoversWorld' would take Esc away for the rest of the session.
splashThreadGone :: String -> IO ()
splashThreadGone why = do
  writeIORef gWindowShown False
  putStrLn ("[SPLASH] thread stopped: " ++ why)
  hFlush stdout
  writeIORef gRunning False

-- | Point the splash at the real world window once it exists, so it covers
-- exactly that rect (handles maximized and borderless-fullscreen alike).
splashAttach :: HWND -> IO ()
splashAttach h = writeIORef gMainHwnd h

-- | The world window 'splashAttach' was given (nullPtr before it). The window-rect save (backlog d)
-- reads it at the Graphics switch to fullscreen, where no HWND is in scope.
splashWorldWindow :: IO HWND
splashWorldWindow = readIORef gMainHwnd

-- | Record a real load milestone.
splashStage :: SplashStage -> IO ()
splashStage s = do
  run <- readIORef gRunning
  when run $ do
    let p = stageProgress s
    -- Monotonic: stages can be reported out of order without the bar going backwards.
    atomicModifyIORef' gTarget (\old -> (max old p, ()))
    -- Witness (one line per milestone, ~16 per launch): the bar's timeline can be read from a log.
    putStrLn ("[SPLASH] stage " ++ show s ++ " -> " ++ show (round (p * 100) :: Int) ++ "%")
    hFlush stdout

-- | Progress INSIDE a bounded wait: @frac@ (0..1) of the way from stage @from@ to stage @to@. For a step whose
-- end is guaranteed by a deadline (the interest-list reset), elapsed / deadline is real progress: the step is
-- over by then. Monotonic like 'splashStage', and it never reaches @to@ itself (only the real milestone does).
splashStageFraction :: SplashStage -> SplashStage -> Double -> IO ()
splashStageFraction from to frac = do
  run <- readIORef gRunning
  when run $ do
    let a = stageProgress from
        b = stageProgress to
        f = realToFrac (max 0 (min 0.98 frac)) :: Float
        p = a + (b - a) * f
    atomicModifyIORef' gTarget (\old -> (max old p, ()))

-- | Hand off to the live world: snap to 100% and hide. NON-BLOCKING — called
-- from the render thread, so it must not stall the frame loop. The splash
-- thread paints the final 100% state, holds it briefly, then hides the window.
splashFinish :: IO ()
splashFinish = do
  run <- readIORef gRunning
  vis <- readIORef gVisible
  up  <- readIORef gTpUp
  -- (b): a render-drawn teleport screen closes here, at once (the caller stops drawing it this frame).
  -- Not gated on gRunning: gTpUp is only ever set while it ran, and a splash thread that died
  -- mid-teleport must not leave the render-thread screen 'active' for every later frame.
  -- [ESC-PICTURE] Also when gVisible is still set: a refused teleport sets it, and only the splash thread takes it back,
  -- which can stall. gTpUp must not outlive the next good teleport because of that.
  when up $ do
    writeIORef gTarget $! 1.0
    writeIORef gTpUp False
    writeIORef gTpHint False
    writeIORef gTeleport False
    putStrLn "[SPLASH] 100% at destination settled frame — closing (render thread)"
    hFlush stdout
  when (run && vis) $ do
    writeIORef gTeleportError Nothing
    writeIORef gTarget $! 1.0
    writeIORef gShown 1.0
    writeIORef gFinish True
    tp <- readIORef gTeleport
    putStrLn (if tp then "[SPLASH] 100% at destination settled frame — closing"
                    else "[SPLASH] 100% at first world frame — closing")
    hFlush stdout

-- | Re-show the SAME splash for a teleport: reset the bar to 0 and put the
-- window back over the world. No second code path — same window, same artwork,
-- same bar and dots as the approved launch screen.
splashBeginTeleport :: IO ()
splashBeginTeleport = do
  run <- readIORef gRunning
  when run $ do
    writeIORef gFinish False
    writeIORef gTeleport True
    writeIORef gTeleportError Nothing
    writeIORef gTeleportErrorTicks 0
    writeIORef gTpHint False
    writeIORef gTpSkip False
    writeIORef gTarget $! tpStageValue (teleportProgress TPStart)
    writeIORef gShown 0
    writeIORef gTpName Nothing
    if splashTpImGuiOn
      then do
        -- (b): the render thread draws this screen; this thread's window stays hidden (it stalls after a
        -- TP's hide, cause A3, PARKED: after (b) no teleport depends on it).
        writeIORef gTpUp True
        putStrLn "[SPLASH] teleport loading screen up (render thread)"
      else do
        writeIORef gTpNeed True          -- [TPMIN 6] the splash thread takes the next picture
        writeIORef gVisible True
        putStrLn "[SPLASH] teleport loading screen up"
    hFlush stdout

-- | Record a real teleport milestone.
splashTeleportStage :: TeleportStage -> IO ()
splashTeleportStage = splashTeleportFraction . teleportProgress

-- | Raw-fraction form of 'splashTeleportStage'. TeleportHandler.hs drives the
-- bar through this (as the @tcSplashProgress@ callback) so that cross-platform
-- module never has to import this Windows-only one.
splashTeleportFraction :: Float -> IO ()
splashTeleportFraction p = do
  run <- readIORef gRunning
  tp  <- readIORef gTeleport
  when (run && tp) $
    atomicModifyIORef' gTarget (\old -> (max old (tpStageValue p), ()))

-- | [TPMIN] The fill once the first objects are in (TeleportSplashPolicy.tpFill, 0.55..0.97), fed by
-- the handover. Not rescaled; the bar's target only ever takes the max.
splashTeleportSetFill :: Float -> IO ()
splashTeleportSetFill f = do
  run <- readIORef gRunning
  tp  <- readIORef gTeleport
  when (run && tp) $
    atomicModifyIORef' gTarget (\old -> (max old f, ()))

-- | [TPMIN] Show the skip hint (the handover calls this when it arms; phase 1 already held the floor).
splashTeleportShowHint :: IO ()
splashTeleportShowHint = writeIORef gTpHint True

-- | [TPMIN] WndProc's key-down: counts as a skip only while the hint is on the teleport screen.
splashTeleportNoteKey :: IO ()
splashTeleportNoteKey = do
  hint <- readIORef gTpHint
  vis  <- readIORef gVisible
  up   <- readIORef gTpUp
  tp   <- readIORef gTeleport
  when (hint && (vis || up) && tp) $ writeIORef gTpSkip True

-- | [TPMIN] A skip was asked for on this teleport (reset by 'splashBeginTeleport').
splashTeleportSkipRequested :: IO Bool
splashTeleportSkipRequested = readIORef gTpSkip

-- | [TPMIN 6] The destination's name for the overlay (OpenGirl's handover, render thread, once the
-- destination's first objects are in). Forced HERE, on the caller's thread, so the splash thread only
-- ever reads a value. Reset to nothing by 'splashBeginTeleport'.
splashTeleportSetName :: String -> IO ()
splashTeleportSetName s0 = do
  let s = filter (/= '\0') s0
  _ <- evaluate (length s)
  old <- readIORef gTpName
  unless (null s || old == Just s) $ writeIORef gTpName $! Just s

-- | True while the teleport loading screen owns the splash.
splashTeleportActive :: IO Bool
splashTeleportActive = do
  vis <- readIORef gVisible
  up  <- readIORef gTpUp
  tp  <- readIORef gTeleport
  return ((vis || up) && tp)

-- | [ESC-PICTURE] True while a picture really hides the world and the interface: the splash window is on the screen (the launch
-- picture, the reason of a refused teleport), or the render thread draws the teleport picture. Not 'splashTeleportActive': that
-- says a picture SHOULD be up, and after a refused teleport only the splash thread takes it back, which can stall; Esc would
-- then do nothing for the rest of the session.
splashCoversWorld :: IO Bool
splashCoversWorld = do
  shown <- readIORef gWindowShown
  up    <- readIORef gTpUp
  tp    <- readIORef gTeleport
  return (shown || (up && tp))

-- | Tests only (the Gate's [ESC-PICTURE] rows), without a window or a teleport: is the window on the screen, is it asked for,
-- does the render thread draw the picture, is it a teleport.
splashFlagsForTest :: (Bool, Bool, Bool, Bool) -> IO ()
splashFlagsForTest (shown, asked, drawn, tp) =
  writeIORef gWindowShown shown >> writeIORef gVisible asked >> writeIORef gTpUp drawn >> writeIORef gTeleport tp

-- ================================================================
-- A16 (owner rule: never a black screen during loading): the render thread's copy
-- ================================================================
--
-- While a teleport loading screen is up, OpenGirl's loadingLoop presented ONLY a black fill under this
-- window, so this window was the only thing on screen that was not black. When this thread's loop stalls
-- (BH1-F1, cause class A3: the idle loop stops after a TP's hide; WHERE it blocks was never reproduced),
-- every later teleport was ~5 s of black. So the render thread now draws the SAME composition under this
-- window: same layout ('layoutOf'), same colours, same corner fraction, the same artwork file (loadingLoop
-- passes the texture it already holds for assets/opengirl_logo.png, which 'loadArt' reads too). A healthy
-- splash covers it; a stalled one leaves our loading screen, never black. The ImGui text has no extent
-- query on this path, so the two labels are centred by a 0.55 em average glyph width.

-- | The bar's REAL progress (milestone value), for the render thread's copy. Not 'gShown': that is eased
-- by this thread and freezes with it. Every write to gTarget is strict ('$!' or 'atomicModifyIORef''), so
-- this read never forces a thunk this thread may be forcing too (PIN_RENDER caller, see CLAUDE.md forkIO).
splashTeleportTargetNow :: IO Float
splashTeleportTargetNow = readIORef gTarget

-- | The teleport composition as ImGui draw commands, in client pixels of a @w@ x @h@ window: black
-- pillarbox, the artwork (@texId@, aspect @aspect@; 0 = none loaded), the bar (turquoise outline, white
-- interior, pink fill to @progress@), "LOADING" + @dots@ and the percentage. Draw-list commands only;
-- the caller wraps them in its own window. Pure.
splashTeleportLoadingCmds :: Word64 -> Float -> Int -> Int -> Float -> Int -> [UICmd]
splashTeleportLoadingCmds texId aspect w h progress dots =
  [ DrawRectFilled 0 0 (fi w) (fi h) pr pg pb ]
  ++ [ DrawImage texId (fi artX) (fi artY) (fi artW) (fi artH) | texId /= 0 ]
  ++ [ DrawRectFilledRounded (fi barX) (fi barY) (fi barW) (fi barH) tr tg tb rOuter
     , DrawRectFilledRounded (fi innerX) (fi innerY) (fi innerW) (fi innerH) wr wg wb rInner ]
  ++ [ DrawRectFilledRounded (fi innerX) (fi innerY) (fi fillW) (fi innerH) kr kg kb (min rInner (fi fillW / 2))
     | fillW > 0 ]
  ++ label (centredX labelMeasure textPxF) labelY textPxF labelText
  ++ label (centredX pctText pctPx) (fi barY + (fi barH - pctPx * 1.2) / 2) pctPx pctText
  where
    ((artX, artY, artW, artH), (_, textPx), (barX, barY, barW, barH), outline) = layoutOf w h aspect
    fi :: Int -> Float
    fi = fromIntegral
    p = max 0 (min 1 progress)
    innerX = barX + outline
    innerY = barY + outline
    innerW = barW - 2 * outline
    innerH = barH - 2 * outline
    fillW = round (fi innerW * p) :: Int
    rOuter = barCornerRadiusF * fi barH
    rInner = max 1 (rOuter - fi outline)
    textPxF = fi textPx
    pctPx = max 12 (fi barH * 0.58)
    labelText = T.pack ("LOADING" ++ replicate (max 1 (min 3 dots)) '.')
    labelMeasure = T.pack "LOADING..."   -- anchored on the widest form, as the GDI painter does
    pctText = T.pack (show (floor (p * 100) :: Int) ++ "%")
    textGap = fi (max 3 (round (mockTextGapF * fi artH) :: Int))
    labelY = fi barY - textGap - textPxF * 1.25
    centredX s px = (fi w - 0.55 * px * fi (T.length s)) / 2
    label x y px s = [ SetCursorPos x y, PushFont px False, ColorText s tr tg tb, PopFont ]
    (pr, pg, pb) = unpackRGB pillarbox
    (tr, tg, tb) = unpackRGB turquoise
    (wr, wg, wb) = unpackRGB white
    (kr, kg, kb) = unpackRGB pinkFill
    -- 'rgb' packs a GDI COLORREF (0x00BBGGRR); ImGui wants 0..1 floats.
    unpackRGB c = ( fromIntegral (c .&. 0xFF) / 255
                  , fromIntegral ((c `shiftR` 8) .&. 0xFF) / 255
                  , fromIntegral ((c `shiftR` 16) .&. 0xFF) / 255 )

-- | Replace the TP loading band with a bounded terminal error state. The
-- persistent splash thread hides the window after the hold, revealing the
-- origin frame that continued to own the main window throughout the failed TP.
splashTeleportError :: String -> IO ()
splashTeleportError reason = do
  run <- readIORef gRunning
  when run $ do
    writeIORef gFinish False
    writeIORef gTeleport True
    writeIORef gTeleportError (Just reason)
    writeIORef gTpUp False   -- (b): the rare error hold stays on this thread's window, as before
    writeIORef gTeleportErrorTicks 0
    writeIORef gVisible True
    putStrLn $ "[SPLASH] teleport error: " ++ reason
    hFlush stdout

-- ================================================================
-- Splash thread
-- ================================================================

splashThread :: IO ()
splashThread = do
  loadArt
  -- [TPMIN 6] This thread's OWN read of the switch: it never forces the 'splashTpMinOn' CAF
  -- (OpenGirl's thread owns that one). Same variable, same rule, so the two always agree.
  tpOn <- (/= Just "0") <$> lookupEnv "OPENGIRL_TP_MINTIME"
  -- (b): with the render-thread teleport screen on, this thread never decodes a teleport picture. Its OWN
  -- read of OPENGIRL_TP_IMGUI too (never the 'splashTpImGuiOn' CAF, which forces 'splashTpMinOn'):
  -- tpOn && not (tpOn && imgui) == tpOn && not imgui.
  tpImGui <- (/= Just "0") <$> lookupEnv "OPENGIRL_TP_IMGUI"
  writeIORef gTpEnabled (tpOn && not tpImGui)
  hInst <- getModuleHandle
  cursor <- loadCursor
  wndProcPtr <- mkWndProc splashWndProc
  withWideString splashClassName $ \classNameW ->
    withWideString "OpenGirl" $ \titleW -> do
      _ <- registerClassEx 0 wndProcPtr hInst cursor classNameW
      windowed0 <- readIORef gWindowed
      (x0, y0, w0, h0) <- initialRect windowed0
      hwnd <- createWindowEx
                ((if windowed0 then 0 else wsExTopmost) .|. wsExNoActivate .|. wsExToolWindow)
                classNameW titleW wsPopup
                (fromIntegral x0) (fromIntegral y0)
                (fromIntegral w0) (fromIntegral h0)
                nullPtr nullPtr hInst nullPtr
      if hwnd == nullPtr
        then putStrLn "[SPLASH] CreateWindowEx failed — continuing without splash"
        else do
          writeIORef gSplashHwnd hwnd
          putStrLn "[SPLASH] up"
          hFlush stdout
          -- Never returns: the thread (and window) persist for the process so a
          -- teleport can re-show them. runLoop shows/hides on the edges.
          runLoop hwnd 0

splashClassName :: String
splashClassName = "OpenGirlSplash"

-- | Main animation loop: pump our own queue, follow the world window, ease the
-- bar toward the real progress value, repaint, sleep.
runLoop :: HWND -> Int -> IO ()
runLoop hwnd !tick = do
  pumpOwnQueue
  vis <- readIORef gVisible
  if not vis
    then do
      -- Idle between phases: the thread and window persist so a teleport can
      -- re-show them instantly, but nothing is painted and the tick is slow.
      tpPreload
      threadDelay 120000
      runLoop hwnd tick
    else do
      tpServiceShow   -- [TPMIN 6] before the edge's paint, so a teleport opens on its picture
      -- Show on the hidden→visible edge (launch, and again on every teleport).
      -- Compose the frame BEFORE showing so the window never flashes undefined.
      shownNow <- readIORef gWindowShown
      unless shownNow $ do
        paint hwnd tick
        showWindow hwnd swShowNoActivate
        writeIORef gWindowShown True
      followMainWindow hwnd
      -- Ease the displayed value toward the real one. This smooths the motion
      -- between milestones but NEVER runs ahead of a real stage.
      tgt <- readIORef gTarget
      modifyIORef' gShown $ \cur ->
        let nxt = cur + (tgt - cur) * 0.18
        in if abs (tgt - cur) < 0.0015 then tgt else min tgt nxt
      paint hwnd tick
      fin <- readIORef gFinish
      mError <- readIORef gTeleportError
      errorTicks <- case mError of
        Nothing -> pure 0
        Just _  -> atomicModifyIORef' gTeleportErrorTicks $ \n ->
                     let !n' = n + 1 in (n', n')
      if isJust mError && errorTicks >= teleportErrorHoldTicks
        then do
          putStrLn "[SPLASH] teleport error hold complete — returning control at origin"
          hFlush stdout
          showWindow hwnd swHide
          writeIORef gWindowShown False
          writeIORef gVisible False
          writeIORef gFinish False
          writeIORef gTeleport False
          writeIORef gTeleportError Nothing
          writeIORef gTeleportErrorTicks 0
          tpAfterHide
          runLoop hwnd (tick + 1)
        else if fin
          then do
            threadDelay 140000  -- hold the finished bar so 100% is actually seen
            showWindow hwnd swHide
            writeIORef gWindowShown False
            writeIORef gVisible False
            writeIORef gFinish False
            writeIORef gTeleport False
            tpAfterHide
            runLoop hwnd (tick + 1)
          else do
            threadDelay tickMicros
            runLoop hwnd (tick + 1)

-- | Drain this thread's message queue (per-thread — never touches the main
-- thread's queue, so it cannot interfere with the world window's pump).
pumpOwnQueue :: IO ()
pumpOwnQueue = allocaBytes 48 $ \msgPtr -> do
  let go = do
        got <- peekMessage (castPtr msgPtr :: Ptr MSG)
        when got $ do
          translateMessage (castPtr msgPtr)
          dispatchMessage (castPtr msgPtr)
          go
  go

-- | Keep the splash exactly over the world window once that exists, and keep it
-- topmost. Covers the maximized arm and the borderless WS_POPUP arm identically.
followMainWindow :: HWND -> IO ()
followMainWindow hwnd = do
  mh <- readIORef gMainHwnd
  windowed <- readIORef gWindowed
  -- Windowed (owner 09-27): be an OWNED window of the world window -- always above the viewer,
  -- never above other applications -- and drop topmost (a runtime switch may have left it set).
  -- Fullscreen keeps the original topmost placement.
  let insertAfter = if windowed then hwndNoTopmost else hwndTopmost
  when (mh /= nullPtr && windowed) $ do
    owner <- readIORef gOwner
    when (owner /= mh) $ do
      _ <- c_SetWindowLongPtr hwnd gwlpHwndParent (ptrToIntPtr mh)
      _ <- c_SetWindowPos hwnd hwndNoTopmost 0 0 0 0 (swpNoActivate .|. swpNoMove .|. swpNoSize)
      writeIORef gOwner mh
  when (mh /= nullPtr) $ allocaBytes 16 $ \r -> do
    ok <- c_GetWindowRect mh r
    when (ok /= 0) $ do
      l <- peekByteOff r 0  :: IO Int32
      t <- peekByteOff r 4  :: IO Int32
      rr <- peekByteOff r 8  :: IO Int32
      bb <- peekByteOff r 12 :: IO Int32
      let w = rr - l
          h = bb - t
      when (w > 0 && h > 0) $ do
        (_, _, _, cw, ch) <- readIORef gSurface
        allocaBytes 16 $ \sr -> do
          okS <- c_GetWindowRect hwnd sr
          sl <- if okS /= 0 then peekByteOff sr 0 else return (0 :: Int32)
          st <- if okS /= 0 then peekByteOff sr 4 else return (0 :: Int32)
          when (sl /= l || st /= t || cw /= fromIntegral w || ch /= fromIntegral h) $ do
            _ <- c_SetWindowPos hwnd insertAfter l t w h swpNoActivate
            return ()

-- ================================================================
-- Painting
-- ================================================================

-- | Composition geometry derived from the mockup's proportions.
--   art rect, "LOADING" text band, bar rect, outline thickness
layoutOf :: Int -> Int -> Float -> ((Int, Int, Int, Int), (Int, Int), (Int, Int, Int, Int), Int)
layoutOf w h aspect =
  let fw = fromIntegral w :: Float
      fh = fromIntegral h :: Float
      -- Fill the window with the artwork, preserving aspect (letterboxed on the
      -- long axis). In a landscape window the portrait artwork fits by height,
      -- reproducing the mockup's full-bleed composition.
      (artWf, artHf) = if fh * aspect <= fw
                         then (fh * aspect, fh)      -- fit by height
                         else (fw, fw / aspect)      -- fit by width
      artWi = round artWf
      artHi = round artHf
      artX  = (w - artWi) `div` 2
      artY  = (h - artHi) `div` 2
      -- Loading elements positioned WITHIN the artwork rect (mockup fractions),
      -- so they land in the artwork's own bottom whitespace exactly as drawn.
      textTop = artY + round (mockTextTopF * artHf)
      textPx  = max 10 (round (mockTextPxF  * artHf))
      barTop  = artY + round (mockBarTopF   * artHf)
      barH    = max 8  (round (mockBarHF    * artHf))
      barX    = artX + round (mockBarXF     * artWf)
      barW    = max 40 (round (mockBarWF    * artWf))
      outline = max 1  (round (mockOutlineF * artHf))
  in ((artX, artY, artWi, artHi), (textTop, textPx), (barX, barTop, barW, barH), outline)

-- ================================================================
-- NO-BLACK: the world window paints the loading screen itself
-- ================================================================
--
-- Owner rule 2026-09-29 (Discord 09:22): "We shouldn't see a black screen at all ever during
-- loading. Only our opengirl loading screen." The splash window covers the world window, but the
-- WORLD window itself had nothing to show until Vulkan presented: its class has no background
-- brush and its WM_PAINT went to DefWindowProc, so its client area was unpainted black. Any gap
-- in the cover showed that black: the moments before the splash re-seats over a new or resized
-- world window, and above all a hung window, which Windows ghosts from its last painted content.
--
-- So until the world presents its own first frame, the world window's WM_PAINT draws the SAME
-- static composition the splash uses (black pillarbox + the artwork, 'composeStatic') straight
-- into its paint DC. Main thread (the world window's WndProc, PIN_RENDER). The artwork is an
-- immutable pixel vector read from an IORef, and the paint DC is this thread's own, so nothing
-- is shared with the splash thread. Before the artwork has loaded, the fallback is the same
-- pillarbox colour the splash starts from. Opt-out: OPENGIRL_WORLD_LOADING_PAINT=0.

-- | False from the world window's creation until the frame loop presents a world frame.
{-# NOINLINE gWorldPresenting #-}
gWorldPresenting :: IORef Bool
gWorldPresenting = unsafePerformIO (newIORef False)

-- | Mark the world as presenting (the frame loop owns the window's content from now on).
splashWorldPresenting :: Bool -> IO ()
splashWorldPresenting = writeIORef gWorldPresenting

{-# NOINLINE worldPaintOn #-}
worldPaintOn :: Bool
worldPaintOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_WORLD_LOADING_PAINT")

-- | The world window's WM_PAINT. Returns True when it painted (the caller returns 0), False
-- when the world owns the window's content (the caller falls through to DefWindowProc).
splashWorldPaint :: HWND -> IO Bool
splashWorldPaint hwnd = do
  presenting <- readIORef gWorldPresenting
  if presenting || not worldPaintOn then pure False else
    allocaBytes 72 $ \ps -> do          -- PAINTSTRUCT, 72 bytes on x64
      hdc <- c_BeginPaint hwnd ps
      when (hdc /= nullPtr) $ do
        (cw, ch) <- clientSize hwnd
        when (cw > 0 && ch > 0) $ composeStatic hdc cw ch
      _ <- c_EndPaint hwnd ps
      pure True

paint :: HWND -> Int -> IO ()
paint hwnd tick = do
  hdc <- c_GetDC hwnd
  when (hdc /= nullPtr) $ do
    (cw, ch) <- clientSize hwnd
    when (cw > 0 && ch > 0) $ do
      changed <- ensureSurface hdc cw ch
      (mem, _, _, _, _) <- readIORef gSurface
      when (mem /= nullPtr) $ do
        dirty <- atomicModifyIORef' gStaticDirty (\d -> (False, d))
        -- [TPMIN 6] gTeleport FIRST; a picture exists only when this thread's own switch read was on.
        tp <- readIORef gTeleport
        mPic <- if tp then readIORef gTpPic else pure Nothing
        case mPic of
          Just pic -> do
            -- The picture lives on its own static surface: the overlay's alpha line is re-laid
            -- over a clean copy every tick instead of accumulating toward white.
            fresh <- ensureSurfaceIn gTpStatic hdc cw ch
            (st, _, _, _, _) <- readIORef gTpStatic
            when (st /= nullPtr) $ do
              when (fresh || changed || dirty) $ composeTpStatic st cw ch pic
              _ <- c_BitBlt mem 0 0 (fromIntegral cw) (fromIntegral ch) st 0 0 srcCopy
              paintTpOverlay mem st cw ch tick
          Nothing -> do
            when (changed || dirty) $ composeStatic mem cw ch
            paintDynamic mem cw ch tick
        _ <- c_BitBlt hdc 0 0 (fromIntegral cw) (fromIntegral ch) mem 0 0 srcCopy
        return ()
    _ <- c_ReleaseDC hwnd hdc
    return ()

-- | Static layer: black pillarbox page + the artwork at native aspect.
-- Drawn once per size change.
composeStatic :: Ptr () -> Int -> Int -> IO ()
composeStatic mem w h = do
  fillRectC mem 0 0 w h pillarbox
  art <- readIORef gArt
  case art of
    Nothing -> return ()
    Just (iw, ih, pix) -> do
      let aspect = fromIntegral iw / fromIntegral ih :: Float
          (artRect, _, _, _) = layoutOf w h aspect
      blitBGRA mem artRect iw ih pix

-- | Stretch a top-down BGRA image (@iw@ x @ih@) into @(x, y, w, h)@ with HALFTONE.
blitBGRA :: Ptr () -> (Int, Int, Int, Int) -> Int -> Int -> VS.Vector Word8 -> IO ()
blitBGRA mem (ax, ay, aw, ah) iw ih pix = do
      _ <- c_SetStretchBltMode mem stretchHalftone
      VS.unsafeWith pix $ \src ->
        allocaBytes 40 $ \bi -> do
          fillBytes bi 0 40
          pokeByteOff bi 0  (40 :: Word32)              -- biSize
          pokeByteOff bi 4  (fromIntegral iw :: Int32)  -- biWidth
          pokeByteOff bi 8  (negate (fromIntegral ih) :: Int32) -- top-down
          pokeByteOff bi 12 (1 :: Word16)               -- biPlanes
          pokeByteOff bi 14 (32 :: Word16)              -- biBitCount
          pokeByteOff bi 16 (0 :: Word32)               -- BI_RGB
          _ <- c_StretchDIBits mem
                 (fromIntegral ax) (fromIntegral ay)
                 (fromIntegral aw) (fromIntegral ah)
                 0 0 (fromIntegral iw) (fromIntegral ih)
                 (castPtr src) bi 0 srcCopy
          return ()

-- | Dynamic layer: the "LOADING" line and the progress bar.
--
-- This is the band a launch menu would later take over (see module header).
paintDynamic :: Ptr () -> Int -> Int -> Int -> IO ()
paintDynamic mem w h tick = do
  art <- readIORef gArt
  let aspect = case art of
                 Just (iw, ih, _) -> fromIntegral iw / fromIntegral ih :: Float
                 Nothing          -> 0.6667
      ((artX, artY, artW, artH), (_, textPx), (barX, barY, barW, barH), outline) = layoutOf w h aspect
      textGap = max 3 (round (mockTextGapF * fromIntegral artH :: Float))

  (fLoad, fPct, fErrorBody) <- ensureFonts textPx barH
  _ <- c_SetBkMode mem transparentBk
  _ <- c_SetTextColor mem turquoise

  -- "LOADING" + blinking dots: one, two, three, reset. The word is anchored at
  -- the centre of the WIDEST form so the text never jitters as dots appear.
  let dots  = (tick `div` dotStepTicks) `mod` 3 + 1
      label = "LOADING" ++ replicate dots '.'
  oldF <- c_SelectObject mem fLoad
  -- Owner revision (1/4): TextOut anchors the text CELL top (internal leading
  -- included), so the mockup's raw fraction let the glyphs land on the bar.
  -- Measure the rendered block and seat it a clear gap ABOVE the bar instead.
  (wFull, textBlockH) <- textExtent mem "LOADING..."
  let textY   = barY - textGap - textBlockH
      bandTop = max artY (textY - 4)
      bandBot = artY + artH
  -- Clear the band so last frame's dots/fill are gone. Sits below the artwork's
  -- content box (which ends at 83.5% of the art height), so it never erases art.
  --
  -- ⚠ CLAMPED TO THE ARTWORK RECT, and that is load-bearing since the pillarbox
  -- landed. This ran full-window (0..w, bandTop..h) and cleared to WHITE, which
  -- on a black-barred page would repaint both side bars white every single
  -- frame — the bars would exist in composeStatic and then be erased ~30x a
  -- second by the animation. Clearing only inside the artwork rect keeps the
  -- band white where the mockup is white and leaves the bars black.
  fillRectC mem artX bandTop artW (max 0 (bandBot - bandTop)) white
  drawText mem ((w - wFull) `div` 2) textY label
  _ <- c_SelectObject mem oldF

  -- Progress bar: thick turquoise outline, pink fill, ROUNDED corners.
  shown <- readIORef gShown
  let p      = max 0 (min 1 shown)
      innerX = barX + outline
      innerY = barY + outline
      innerW = barW - 2 * outline
      innerH = barH - 2 * outline
      fillW  = round (fromIntegral innerW * p :: Float)
      -- GDI wants the full ellipse axis, so radius * 2.
      rOuter = max 2 (round (2 * barCornerRadiusF * fromIntegral barH :: Float))
      rInner = max 1 (rOuter - outline)
  fillRoundRect mem barX   barY   barW   barH   rOuter turquoise  -- outline
  fillRoundRect mem innerX innerY innerW innerH rInner white      -- interior
  -- Clip the progress fill to the rounded interior so it follows the rounded
  -- left end and stops flat at the progress edge.
  when (fillW > 0) $ do
    rgn <- c_CreateRoundRectRgn (fromIntegral innerX) (fromIntegral innerY)
             (fromIntegral (innerX + innerW + 1)) (fromIntegral (innerY + innerH + 1))
             (fromIntegral rInner) (fromIntegral rInner)
    _ <- c_SelectClipRgn mem rgn
    fillRectC mem innerX innerY fillW innerH pinkFill
    _ <- c_SelectClipRgn mem nullPtr
    _ <- c_DeleteObject rgn
    return ()

  oldF2 <- c_SelectObject mem fPct
  _ <- c_SetTextColor mem turquoise
  let pctStr = show (floor (p * 100) :: Int) ++ "%"
  (pw, ph) <- textExtent mem pctStr
  drawText mem ((w - pw) `div` 2) (barY + (barH - ph) `div` 2) pctStr
  _ <- c_SelectObject mem oldF2
  mError <- readIORef gTeleportError
  case mError of
    Nothing -> pure ()
    Just reason -> paintTeleportError mem (artX, artY, artW, artH)
                     barH fLoad fErrorBody reason
  return ()

-- | Fonts are cached and only rebuilt when the layout size changes.
ensureFonts :: Int -> Int -> IO (Ptr (), Ptr (), Ptr ())
ensureFonts textPx barH = do
  (f1, f2, f3, key) <- readIORef gFonts
  let k = textPx * 1000 + barH
  if f1 /= nullPtr && key == k
    then return (f1, f2, f3)
    else do
      when (f1 /= nullPtr) $ c_DeleteObject f1 >> return ()
      when (f2 /= nullPtr) $ c_DeleteObject f2 >> return ()
      when (f3 /= nullPtr) $ c_DeleteObject f3 >> return ()
      f1' <- mkFont loadingFace textPx
      f2' <- mkFont percentFace (max 12 (round (fromIntegral barH * 0.58 :: Float)))
      f3' <- mkFont percentFace (max 12 (round (fromIntegral barH * 0.34 :: Float)))
      writeIORef gFonts (f1', f2', f3', k)
      return (f1', f2', f3')

-- | Terminal TP view drawn over the loading band. It uses the same persistent
-- window/artwork but replaces animation + bar with a readable failure title and
-- the simulator's human reason. Word wrapping is measured with GDI, not guessed
-- by character count, so the full region-full sentence survives DPI changes.
paintTeleportError
  :: Ptr () -> (Int, Int, Int, Int) -> Int
  -> Ptr () -> Ptr () -> String -> IO ()
paintTeleportError mem (artX, artY, artW, artH) barH fTitle fBody reason = do
  let contentBottom = artY + round (0.835 * fromIntegral artH :: Float)
      bandBottom = artY + artH
      pad = max 5 (barH `div` 10)
      maxTextW = max 1 (artW - 4 * pad)
      title = "TELEPORT FAILED"
  fillRectC mem artX contentBottom artW (max 0 (bandBottom - contentBottom)) white
  _ <- c_SetBkMode mem transparentBk
  _ <- c_SetTextColor mem errorRed
  oldTitle <- c_SelectObject mem fTitle
  (titleW, titleH) <- textExtent mem title
  let titleY = contentBottom + pad
  drawText mem (artX + (artW - titleW) `div` 2) titleY title
  _ <- c_SelectObject mem oldTitle
  oldBody <- c_SelectObject mem fBody
  lines' <- wrapMeasured mem maxTextW reason
  (_, lineH0) <- textExtent mem "Ag"
  let lineH = max 1 lineH0
      firstY = titleY + titleH + max 2 (pad `div` 2)
  mapM_ (\(i, line) -> do
            (lineW, _) <- textExtent mem line
            drawText mem (artX + (artW - lineW) `div` 2)
                         (firstY + i * lineH) line)
        (zip [0 :: Int ..] lines')
  _ <- c_SelectObject mem oldBody
  pure ()

-- | Greedy GDI-measured word wrap. No truncation: an unusually long simulator
-- reason may use more rows, but every word remains visible/auditable.
wrapMeasured :: Ptr () -> Int -> String -> IO [String]
wrapMeasured mem maxW input = go [] "" (words input)
  where
    go acc cur [] = pure (reverse (if null cur then acc else cur : acc))
    go acc cur (word : rest) = do
      let candidate = if null cur then word else cur ++ " " ++ word
      (candidateW, _) <- textExtent mem candidate
      if candidateW <= maxW || null cur
        then go acc candidate rest
        else go (cur : acc) word rest

mkFont :: String -> Int -> IO (Ptr ())
mkFont = mkFontW 700

mkFontW :: Int -> String -> Int -> IO (Ptr ())
mkFontW weight face px = withWideString face $ \faceW ->
  -- negative height = em size in pixels; weight 700 = bold; quality 5 = ClearType
  c_CreateFont (negate (fromIntegral px)) 0 0 0 (fromIntegral weight) 0 0 0 1 0 0 5 0 faceW

-- | Filled rounded rectangle (owner revision 2/4). Drawn as a region fill so the
-- interior and the clipped progress fill stay perfectly concentric.
fillRoundRect :: Ptr () -> Int -> Int -> Int -> Int -> Int -> Word32 -> IO ()
fillRoundRect hdc x y w h r color = do
  rgn <- c_CreateRoundRectRgn (fromIntegral x) (fromIntegral y)
           (fromIntegral (x + w + 1)) (fromIntegral (y + h + 1))
           (fromIntegral r) (fromIntegral r)
  br <- c_CreateSolidBrush color
  _ <- c_FillRgn hdc rgn br
  _ <- c_DeleteObject br
  _ <- c_DeleteObject rgn
  return ()

textExtent :: Ptr () -> String -> IO (Int, Int)
textExtent hdc s = withCWStringLen s $ \(p, n) ->
  allocaBytes 8 $ \sz -> do
    _ <- c_GetTextExtent hdc p (fromIntegral n) sz
    cx <- peekByteOff sz 0 :: IO Int32
    cy <- peekByteOff sz 4 :: IO Int32
    return (fromIntegral cx, fromIntegral cy)

drawText :: Ptr () -> Int -> Int -> String -> IO ()
drawText hdc x y s = withCWStringLen s $ \(p, n) -> do
  _ <- c_TextOut hdc (fromIntegral x) (fromIntegral y) p (fromIntegral n)
  return ()

clientSize :: HWND -> IO (Int, Int)
clientSize hwnd = allocaBytes 16 $ \p -> do
  _ <- c_GetClientRectRaw hwnd p
  r <- peekByteOff p 8  :: IO Int32
  b <- peekByteOff p 12 :: IO Int32
  return (fromIntegral r, fromIntegral b)

-- ================================================================
-- Surface + font management
-- ================================================================

-- | Ensure the off-screen surface matches the window. Returns True if it was
-- (re)created, meaning the static layer must be redrawn.
ensureSurface :: Ptr () -> Int -> Int -> IO Bool
ensureSurface = ensureSurfaceIn gSurface

-- | 'ensureSurface' for any surface ref ([TPMIN 6]: the teleport picture's static surface too).
ensureSurfaceIn :: IORef (Ptr (), Ptr (), Ptr (), Int, Int) -> Ptr () -> Int -> Int -> IO Bool
ensureSurfaceIn ref hdc w h = do
  (mem, bmp, old, cw, ch) <- readIORef ref
  if mem /= nullPtr && cw == w && ch == h
    then return False
    else do
      when (mem /= nullPtr) $ do
        _ <- c_SelectObject mem old
        _ <- c_DeleteObject bmp
        _ <- c_DeleteDC mem
        return ()
      mem' <- c_CreateCompatibleDC hdc
      bmp' <- c_CreateCompatibleBitmap hdc (fromIntegral w) (fromIntegral h)
      old' <- c_SelectObject mem' bmp'
      writeIORef ref (mem', bmp', old', w, h)
      return True

-- (No explicit teardown: the splash window, its surface and its fonts live for
-- the process so teleports can reuse them; Windows reclaims them at exit.
-- 'ensureSurface' / 'ensureFonts' already recycle on size changes.)

fillRectC :: Ptr () -> Int -> Int -> Int -> Int -> Word32 -> IO ()
fillRectC hdc x y w h color =
  allocaBytes 16 $ \r -> do
    pokeByteOff r 0  (fromIntegral x :: Int32)
    pokeByteOff r 4  (fromIntegral y :: Int32)
    pokeByteOff r 8  (fromIntegral (x + w) :: Int32)
    pokeByteOff r 12 (fromIntegral (y + h) :: Int32)
    br <- c_CreateSolidBrush color
    _ <- c_FillRect hdc r br
    _ <- c_DeleteObject br
    return ()

-- ================================================================
-- [TPMIN 6] The teleport picture (Yeuph's approved mock-up 11-07; Envy GO 11-08)
-- ================================================================
--
-- A teleport shows one picture from assets/tp/ (manifest.json) full screen: COVER, or FIT over a
-- blurred, darkened copy of itself when covering would crop more than TeleportSplashPolicy allows.
-- Only a corner + the bottom edge carry the overlay: nothing over faces. All of it runs on THIS
-- (splash) thread: the deck, the pick ('tpPickNext': no repeat per round, never back-to-back), and the
-- decode of the NEXT picture while the window is hidden, so a teleport opens on it at once.
-- OPENGIRL_TP_CHEEKY=0 drops the manifest's "cheeky" pictures. No manifest / unreadable pictures =
-- today's screen (logged once). The render thread's A16 copy stays the launch composition.

data TpPic = TpPic
  { tpFile    :: !String
  , tpW       :: !Int
  , tpH       :: !Int
  , tpPix     :: !(VS.Vector Word8)   -- BGRA top-down
  , tpBackPix :: !(VS.Vector Word8)   -- the FIT backdrop: blurred + darkened, same size
  }

-- | The deck: directory, files, the bag left this round, the last pick.
data TpDeck = DeckUnloaded | DeckFailed | TpDeck !FilePath ![String] ![Int] !(Maybe Int)

{-# NOINLINE gTpNeed #-}
gTpNeed :: IORef Bool
gTpNeed = unsafePerformIO (newIORef False)

{-# NOINLINE gTpEnabled #-}
gTpEnabled :: IORef Bool
gTpEnabled = unsafePerformIO (newIORef False)

{-# NOINLINE gTpDeck #-}
gTpDeck :: IORef TpDeck
gTpDeck = unsafePerformIO (newIORef DeckUnloaded)

{-# NOINLINE gTpNext #-}
gTpNext :: IORef (Maybe TpPic)
gTpNext = unsafePerformIO (newIORef Nothing)

{-# NOINLINE gTpPic #-}
gTpPic :: IORef (Maybe TpPic)
gTpPic = unsafePerformIO (newIORef Nothing)

{-# NOINLINE gTpName #-}
gTpName :: IORef (Maybe String)
gTpName = unsafePerformIO (newIORef Nothing)

-- | The splash tick the name was first painted on (-1 = not yet): drives its fade-in.
{-# NOINLINE gTpNameTick #-}
gTpNameTick :: IORef Int
gTpNameTick = unsafePerformIO (newIORef (-1))

-- | The static layer must be recomposed (a new picture, or back from one).
{-# NOINLINE gStaticDirty #-}
gStaticDirty :: IORef Bool
gStaticDirty = unsafePerformIO (newIORef False)

{-# NOINLINE gTpStatic #-}
gTpStatic :: IORef (Ptr (), Ptr (), Ptr (), Int, Int)
gTpStatic = unsafePerformIO (newIORef (nullPtr, nullPtr, nullPtr, 0, 0))

{-# NOINLINE gWhiteDC #-}
gWhiteDC :: IORef (Ptr ())
gWhiteDC = unsafePerformIO (newIORef nullPtr)

{-# NOINLINE gTpFonts #-}
gTpFonts :: IORef (Ptr (), Ptr (), Int)
gTpFonts = unsafePerformIO (newIORef (nullPtr, nullPtr, 0))

tpNameFadeTicks :: Int
tpNameFadeTicks = 12   -- ~0.4 s at 'tickMicros'

-- | Hidden window: decode the next picture ahead of the teleport that will show it.
tpPreload :: IO ()
tpPreload = do
  en   <- readIORef gTpEnabled
  nxt  <- readIORef gTpNext
  deck <- readIORef gTpDeck
  let failed = case deck of { DeckFailed -> True; _ -> False }
  when (en && not (isJust nxt) && not failed) $ tpLoadNext >>= writeIORef gTpNext

-- | Visible: take the picture 'splashBeginTeleport' asked for (preloaded, else decoded now).
tpServiceShow :: IO ()
tpServiceShow = do
  need <- atomicModifyIORef' gTpNeed (\n -> (False, n))
  when need $ do
    writeIORef gTpNameTick (-1)
    en <- readIORef gTpEnabled
    pic <- if not en then pure Nothing else do
      nxt <- readIORef gTpNext
      writeIORef gTpNext Nothing
      maybe tpLoadNext (pure . Just) nxt
    writeIORef gTpPic pic
    writeIORef gStaticDirty True
    forM_ pic $ \p -> putStrLn ("[SPLASH] teleport picture " ++ tpFile p) >> hFlush stdout

tpAfterHide :: IO ()
tpAfterHide = do
  writeIORef gTpPic Nothing
  writeIORef gStaticDirty True

tpLoadNext :: IO (Maybe TpPic)
tpLoadNext = tpLoadNextWith decodeTpPic

-- | The deck pick + one decode. The deck has ONE user at a time: this (splash) thread with the
-- render-thread screen off, the (b) worker with it on ('gTpEnabled' keeps this thread out).
tpLoadNextWith :: (FilePath -> IO (Maybe a)) -> IO (Maybe a)
tpLoadNextWith decode = do
  deck0 <- readIORef gTpDeck
  deck <- case deck0 of
    DeckUnloaded -> tpLoadDeck
    d            -> pure d
  case deck of
    TpDeck dir files bag lastP | not (null files) -> do
      t0 <- getMonotonicTimeNSec
      let (i, bag') = tpPickNext (length files) lastP bag (tpRand t0)
          file = files !! i
      r <- try (decode (dir ++ "/" ++ file))
      case r of
        Right (Just pic) -> do
          writeIORef gTpDeck (TpDeck dir files bag' (Just i))
          t1 <- getMonotonicTimeNSec
          putStrLn ("[SPLASH] teleport picture ready: " ++ file ++ " ("
                    ++ show ((t1 - t0) `div` 1000000) ++ " ms)")
          hFlush stdout
          pure (Just pic)
        bad -> do
          -- Drop it from the deck (indices shift: a fresh round); an empty deck = today's screen.
          let files' = take i files ++ drop (i + 1) files
          writeIORef gTpDeck (if null files' then DeckFailed else TpDeck dir files' [] Nothing)
          putStrLn ("[SPLASH] teleport picture unreadable, dropped: " ++ file
                    ++ either (\(e :: SomeException) -> " (" ++ show e ++ ")") (const "") bad)
          hFlush stdout
          pure Nothing
    _ -> writeIORef gTpDeck DeckFailed >> pure Nothing

-- | Any Int from the monotonic clock (only feeds 'tpPickNext'; non-negative).
tpRand :: Word64 -> Int
tpRand t = fromIntegral (((t `xor` (t `shiftR` 29)) * 0x9E3779B97F4A7C15) `shiftR` 33)

tpLoadDeck :: IO TpDeck
tpLoadDeck = do
  cheekyOn <- (/= Just "0") <$> lookupEnv "OPENGIRL_TP_CHEEKY"
  found <- firstDir ["assets/tp", "../assets/tp", "../../assets/tp"]
  deck <- case found of
    Nothing -> do
      putStrLn "[SPLASH] teleport pictures: no readable assets/tp/manifest.json - teleports keep the launch artwork"
      pure DeckFailed
    Just (dir, entries) -> do
      let files = [f | (f, cheeky) <- entries, cheekyOn || not cheeky]
      putStrLn ("[SPLASH] teleport pictures: " ++ show (length files) ++ " of " ++ show (length entries)
                ++ " from " ++ dir ++ (if cheekyOn then "" else " (OPENGIRL_TP_CHEEKY=0)"))
      pure (if null files then DeckFailed else TpDeck dir files [] Nothing)
  hFlush stdout
  writeIORef gTpDeck deck
  pure deck
  where
    firstDir [] = pure Nothing
    firstDir (d:ds) = do
      r <- try (A.decodeFileStrict' (d ++ "/manifest.json")) :: IO (Either SomeException (Maybe A.Value))
      case r of
        Right (Just v) | Just es <- AT.parseMaybe manifestEntries v -> pure (Just (d, es))
        _ -> firstDir ds
    manifestEntries = A.withObject "manifest" $ \o -> do
      ps <- o A..: AK.fromString "pictures" :: AT.Parser [A.Value]
      mapM (A.withObject "picture" $ \p ->
              (,) <$> (p A..: AK.fromString "file")
                  <*> (fromMaybe False <$> (p A..:? AK.fromString "cheeky"))) ps

decodeTpPic :: FilePath -> IO (Maybe TpPic)
decodeTpPic path = do
  r <- readImage path
  case r of
    Left _ -> pure Nothing
    Right dyn -> do
      let img = convertRGBA8 dyn
          iw  = imageWidth img
          ih  = imageHeight img
          src = imageData img
          -- RGBA -> BGRA (a JPG is opaque: no compositing)
          bgra = VS.generate (iw * ih * 4) $ \i -> case i .&. 3 of
                   0 -> VS.unsafeIndex src (i + 2)
                   1 -> VS.unsafeIndex src i
                   2 -> VS.unsafeIndex src (i - 2)
                   _ -> 255
      if iw <= 0 || ih <= 0 then pure Nothing else do
        pix  <- evaluate bgra
        back <- evaluate (tpBlurBack iw ih pix)
        pure (Just (TpPic path iw ih pix back))

-- ================================================================
-- (b) the teleport picture on the render thread's ImGui path (Envy ruling 2026-11-08)
-- ================================================================
--
-- PIN_SOLE_FORCER(tp-picture): the decode worker is the SOLE forcer of one 'TpReady' (its RGBA vector -- a
-- Storable vector, so WHNF = every byte written -- its file name and sizes) and forces all of it before it
-- publishes it in 'gTpReady'. The render thread only takes forced data ('splashTpTakeReady'), uploads it
-- (PIN_RENDER) and drops it. Never the splash thread ('gTpEnabled' keeps that one out of the deck). At most
-- one decoded picture waits; the worker sleeps on 'gTpWake' (no polling).

data TpReady = TpReady
  { trFile :: !String
  , trW    :: !Int
  , trH    :: !Int
  , trPix  :: !(VS.Vector Word8)   -- RGBA top-down, trW x trH
  }

{-# NOINLINE gTpReady #-}
gTpReady :: IORef (Maybe TpReady)
gTpReady = unsafePerformIO (newIORef Nothing)

{-# NOINLINE gTpWake #-}
gTpWake :: MVar ()
gTpWake = unsafePerformIO newEmptyMVar

-- | The render thread's client size, read by the next decode for its FIT canvas. POD.
{-# NOINLINE gTpScreen #-}
gTpScreen :: IORef (Int, Int)
gTpScreen = unsafePerformIO (newIORef (0, 0))

{-# NOINLINE gTpWorkerUp #-}
gTpWorkerUp :: IORef Bool
gTpWorkerUp = unsafePerformIO (newIORef False)

splashTpSetScreen :: Int -> Int -> IO ()
splashTpSetScreen w h = do
  old <- readIORef gTpScreen
  when (w > 0 && h > 0 && old /= (w, h)) $ w `seq` h `seq` writeIORef gTpScreen (w, h)

-- | Start the worker once (OpenGirl, after the logo upload) and ask it for the first picture.
splashTpWorkerStart :: Int -> Int -> IO ()
splashTpWorkerStart w h = when splashTpImGuiOn $ do
  splashTpSetScreen w h
  started <- atomicModifyIORef' gTpWorkerUp (\s -> (True, s))
  unless started $ do
    _ <- forkIO (tpWorker `catch` \(e :: SomeException) ->
                   putStrLn ("[SPLASH] teleport picture worker stopped: " ++ show e) >> hFlush stdout)
    _ <- tryPutMVar gTpWake ()
    putStrLn "[SPLASH] teleport picture worker up (PIN_SOLE_FORCER tp-picture)"
    hFlush stdout

tpWorker :: IO ()
tpWorker = do
  takeMVar gTpWake
  slot <- readIORef gTpReady
  deck <- readIORef gTpDeck
  let failed = case deck of { DeckFailed -> True; _ -> False }
  when (not (isJust slot) && not failed) $ do
    r <- tpLoadNextWith decodeTpReady
    forM_ r $ \p -> atomicWriteIORef gTpReady (Just p)
  tpWorker

-- | Render thread (PIN_RENDER caller): take the waiting picture, if any, and wake the worker for the next.
splashTpTakeReady :: IO (Maybe TpReady)
splashTpTakeReady = do
  r <- atomicModifyIORef' gTpReady (\s -> (Nothing, s))
  _ <- tryPutMVar gTpWake ()
  pure r

-- | Worker: decode to RGBA. COVER on the current screen = the picture itself; FIT = ONE canvas at the
-- screen's aspect ('tpFitCanvas'), so the render thread holds one texture per picture.
decodeTpReady :: FilePath -> IO (Maybe TpReady)
decodeTpReady path = do
  r <- readImage path
  case r of
    Left _ -> pure Nothing
    Right dyn -> do
      let img = convertRGBA8 dyn
          iw  = imageWidth img
          ih  = imageHeight img
      if iw <= 0 || ih <= 0 then pure Nothing else do
        src <- evaluate (imageData img)
        (sw, sh) <- readIORef gTpScreen
        let cw | sw > 0 && sh > 0 = max 1 (round (fromIntegral ih * fromIntegral sw / (fromIntegral sh :: Float)))
               | otherwise        = iw
            fit = tpPictureFit cw ih iw ih
            (w, pix) | fitCover fit = (iw, src)
                     | otherwise    = (cw, tpFitCanvas cw ih iw ih fit src)
        pix' <- evaluate pix
        _ <- evaluate (sum (map fromEnum path))   -- every Char, not only the spine
        -- The record itself, here: strict fields force w (a selector on the FIT tuple) and ih, so the
        -- render thread receives a constructor, never a thunk (PIN_SOLE_FORCER tp-picture).
        tr <- evaluate (TpReady path w ih pix')
        pure (Just tr)

-- | The FIT presentation as ONE @cw@ x @ch@ image: the blurred, darkened cover backdrop ('tpBlurBack')
-- with the whole picture fitted on top (bilinear). Pure; on the worker.
tpFitCanvas :: Int -> Int -> Int -> Int -> TpFit -> VS.Vector Word8 -> VS.Vector Word8
tpFitCanvas cw ch iw ih fit src = VS.generate (cw * ch * 4) px
  where
    back = tpBlurBack iw ih src
    (fx, fy, fw, fh) = fitRect fit
    (bx, by, bw, bh) = fitBack fit
    px i =
      let c = i .&. 3; p = i `shiftR` 2; x = p `rem` cw; y = p `quot` cw
      in if c == 3 then 255
         else if x >= fx && x < fx + fw && y >= fy && y < fy + fh
           then bilin (srcAt x fx fw iw) (srcAt y fy fh ih) c
           else VS.unsafeIndex back ((clampI (ih - 1) (round (srcAt y by bh ih)) * iw
                                      + clampI (iw - 1) (round (srcAt x bx bw iw))) * 4 + c)
    srcAt :: Int -> Int -> Int -> Int -> Float
    srcAt v o len n = (fromIntegral (v - o) + 0.5) * fromIntegral n / fromIntegral (max 1 len) - 0.5
    bilin :: Float -> Float -> Int -> Word8
    bilin sx sy c =
      let x0 = clampI (iw - 1) (floor sx); y0 = clampI (ih - 1) (floor sy)
          x1 = min (iw - 1) (x0 + 1);      y1 = min (ih - 1) (y0 + 1)
          ax = max 0 (min 1 (sx - fromIntegral x0)); ay = max 0 (min 1 (sy - fromIntegral y0))
          g xx yy = fromIntegral (VS.unsafeIndex src ((yy * iw + xx) * 4 + c)) :: Float
          v = (g x0 y0 * (1 - ax) + g x1 y0 * ax) * (1 - ay) + (g x0 y1 * (1 - ax) + g x1 y1 * ax) * ay
      in fromIntegral (clampI 255 (round v :: Int))
    clampI :: Int -> Int -> Int
    clampI hi v = max 0 (min hi v)

-- | The overlay's live inputs for the render thread: the bar's real progress, the destination name, the
-- skip hint. Every write to these is strict, so this read never forces a thunk.
splashTeleportOverlayNow :: IO (Float, Maybe String, Bool)
splashTeleportOverlayNow = (,,) <$> readIORef gTarget <*> readIORef gTpName <*> readIORef gTpHint

-- | The teleport picture screen as ImGui draw commands in client pixels of a @w@ x @h@ window: black, the
-- picture (@texId@, @tw@ x @th@, placed by 'tpPictureFit'; the window clips a COVER), the bottom-edge line
-- (solid greys: this path has no alpha fill) and the corner text ('tpOverlayLayout'), right-aligned by a
-- 0.55 em average glyph width (no extent query here), each over a dark offset copy. Pure.
splashTeleportPictureCmds :: Word64 -> Int -> Int -> Int -> Int -> Float -> Maybe String -> Bool -> [UICmd]
splashTeleportPictureCmds texId tw th w h fill mName hint =
  [ DrawRectFilled 0 0 (fi w) (fi h) 0 0 0
  , DrawImage texId (fi ix) (fi iy) (fi iw) (fi ih)
  , DrawRectFilled (fi lx) (fi ly) (fi lw) (fi lh) 0.30 0.30 0.30 ]
  ++ [ DrawRectFilled (fi lx) (fi ly) (fi (ovFillW ov)) (fi lh) 0.85 0.85 0.85 | ovFillW ov > 0 ]
  ++ textAt (ovNamePx ov) (tpMainY ov) mainLine
  ++ (if hint then textAt (ovSubPx ov) (ovHintY ov) hintLine else [])
  where
    fi :: Int -> Float
    fi = fromIntegral
    (ix, iy, iw, ih) = fitRect (tpPictureFit w h tw th)
    ov = tpOverlayLayout w h fill
    (lx, ly, lw, lh) = ovLine ov
    sh = fi (ovShadow ov)
    mainLine = T.pack (tpMainLine mName)
    hintLine = T.pack tpHintLine
    -- No extent query on this path: widths are a 0.55 em per glyph estimate, so both lines start at
    -- ONE x (the block's left edge stays straight; an estimate error only moves the whole block). The
    -- hint's width counts even before it shows, so the main line never jumps when it appears.
    estW px s = 0.55 * fi px * fi (T.length s)
    blockX = fi (ovRight ov) - max (estW (ovNamePx ov) mainLine) (estW (ovSubPx ov) hintLine)
    textAt px y s =
      let pxF = fi px
          x = blockX
      in [ SetCursorPos (x + sh) (fi y + sh), PushFont pxF False, ColorText s 0.05 0.05 0.05, PopFont
         , SetCursorPos x (fi y), PushFont pxF False, ColorText s 1 1 1, PopFont ]

-- | The teleport screen's corner text (owner 11-10: one line "Teleporting to [place]", the skip hint
-- under it, aligned; it was three ragged right-aligned lines "Keegan" / "teleporting" / "any key to
-- skip"). The main line is the large size and sits one gap above the hint row.
tpMainLine :: Maybe String -> String
tpMainLine = maybe "Teleporting" ("Teleporting to " ++)

tpHintLine :: String
tpHintLine = "Press any key to skip"

tpMainY :: TpOverlay -> Int
tpMainY ov = ovHintY ov - (ovHintY ov - ovSubY ov - ovSubPx ov) - ovNamePx ov

-- | The FIT backdrop: the picture shrunk 4x (box average), box-blurred (radius 6, two passes per axis,
-- ~ a Gaussian of ~21 source px), darkened to 45 %, then stretched back to full size BILINEARLY so the
-- HALFTONE stretch never shows blocks. Pure; once per picture, on the splash thread.
tpBlurBack :: Int -> Int -> VS.Vector Word8 -> VS.Vector Word8
tpBlurBack iw ih pix = up
  where
    k = 4 :: Int
    sw = max 1 (iw `quot` k)
    sh = max 1 (ih `quot` k)
    clampI hi v = max 0 (min hi v)
    small :: VS.Vector Float      -- sw x sh, channels B G R
    small = VS.generate (sw * sh * 3) $ \j ->
      let c = j `rem` 3; p = j `quot` 3; sx = p `rem` sw; sy = p `quot` sw
          go :: Float -> Int -> Int -> Int -> Float
          go !acc !n dy dx
            | dy >= k   = acc / fromIntegral (max 1 n)
            | dx >= k   = go acc n (dy + 1) 0
            | otherwise =
                let x = min (iw - 1) (sx * k + dx)
                    y = min (ih - 1) (sy * k + dy)
                in go (acc + fromIntegral (VS.unsafeIndex pix ((y * iw + x) * 4 + c))) (n + 1) dy (dx + 1)
      in go 0 0 0 0
    r = 6 :: Int
    boxAxis :: Bool -> VS.Vector Float -> VS.Vector Float
    boxAxis horiz v = VS.generate (sw * sh * 3) $ \j ->
      let c = j `rem` 3; p = j `quot` 3; x = p `rem` sw; y = p `quot` sw
          at d = if horiz then (y * sw + clampI (sw - 1) (x + d)) * 3 + c
                          else (clampI (sh - 1) (y + d) * sw + x) * 3 + c
          go :: Float -> Int -> Float
          go !acc d | d > r     = acc
                    | otherwise = go (acc + VS.unsafeIndex v (at d)) (d + 1)
      in go 0 (negate r) / fromIntegral (2 * r + 1)
    blurred = boxAxis False (boxAxis True (boxAxis False (boxAxis True small)))
    dark = 0.45 :: Float
    up = VS.generate (iw * ih * 4) $ \i ->
      let c = i .&. 3; p = i `shiftR` 2; x = p `rem` iw; y = p `quot` iw
          fx = max 0 ((fromIntegral x + 0.5) / fromIntegral k - 0.5) :: Float
          fy = max 0 ((fromIntegral y + 0.5) / fromIntegral k - 0.5) :: Float
          x0 = min (sw - 1) (truncate fx); y0 = min (sh - 1) (truncate fy)
          x1 = min (sw - 1) (x0 + 1);      y1 = min (sh - 1) (y0 + 1)
          ax = fx - fromIntegral x0;       ay = fy - fromIntegral y0
          g xx yy = VS.unsafeIndex blurred ((yy * sw + xx) * 3 + c)
          v = (g x0 y0 * (1 - ax) + g x1 y0 * ax) * (1 - ay) + (g x0 y1 * (1 - ax) + g x1 y1 * ax) * ay
      in if c == 3 then 255 else fromIntegral (clampI 255 (round (v * dark) :: Int))

-- | The picture's static layer: COVER, or the blurred cover backdrop + the whole picture FIT on top.
composeTpStatic :: Ptr () -> Int -> Int -> TpPic -> IO ()
composeTpStatic dc w h pic = do
  fillRectC dc 0 0 w h pillarbox
  let fit = tpPictureFit w h (tpW pic) (tpH pic)
  unless (fitCover fit) $ blitBGRA dc (fitBack fit) (tpW pic) (tpH pic) (tpBackPix pic)
  blitBGRA dc (fitRect fit) (tpW pic) (tpH pic) (tpPix pic)

-- | The overlay over the picture (TeleportSplashPolicy.tpOverlayLayout): the bottom-edge line (track
-- ~15 % white, fill 60 % white, via AlphaBlend) and the right-aligned corner text with a dark offset
-- pass under the white one. @st@ = the clean static surface (the name fades in by laying it back over).
paintTpOverlay :: Ptr () -> Ptr () -> Int -> Int -> Int -> IO ()
paintTpOverlay mem st w h tick = do
  shown <- readIORef gShown
  let ov = tpOverlayLayout w h shown
      (lx, ly, lw, lh) = ovLine ov
      sh = ovShadow ov
  alphaWhite mem lx ly lw lh 38
  alphaWhite mem lx ly (ovFillW ov) lh 153
  (fName, fSub) <- tpFonts (ovNamePx ov) (ovSubPx ov)
  _ <- c_SetBkMode mem transparentBk
  mError <- readIORef gTeleportError
  case mError of
    Just reason -> paintTeleportError mem (0, 0, w, h) (2 * ovSubPx ov) fName fSub reason
    Nothing -> do
      mName <- readIORef gTpName
      let mainLine = tpMainLine mName
          mainY = tpMainY ov
      -- Real extents here: both lines start at one x = right edge - the wider line (hint counted
      -- even before it shows, so the main line never jumps).
      (mw, _) <- withFont mem fName (textExtent mem mainLine)
      (hw, _) <- withFont mem fSub (textExtent mem tpHintLine)
      let x = max 0 (ovRight ov - max mw hw)
      (nw, nh) <- shadowTextAt mem fName x mainY sh mainLine
      forM_ mName $ \_ -> do
        t0 <- readIORef gTpNameTick
        when (t0 < 0) $ writeIORef gTpNameTick tick
        let age = if t0 < 0 then 0 else tick - t0
        when (age < tpNameFadeTicks) $ do
          let x0 = max 0 (x - 1)
              y0 = max 0 mainY
              rw = min (w - x0) (nw + sh + 2)
              rh = min (h - y0) (nh + sh + 1)
              a  = fromIntegral (255 - (255 * age) `div` tpNameFadeTicks) :: Word32
          when (rw > 0 && rh > 0) $ void $
            c_AlphaBlend mem (fromIntegral x0) (fromIntegral y0) (fromIntegral rw) (fromIntegral rh)
                         st  (fromIntegral x0) (fromIntegral y0) (fromIntegral rw) (fromIntegral rh)
                         (blendConst a)
      hint <- readIORef gTpHint
      when hint $ void (shadowTextAt mem fSub x (ovHintY ov) sh tpHintLine)

-- | Text starting at @x@ (top @y@): a dark pass offset by @sh@, then white. Returns the extent.
shadowTextAt :: Ptr () -> Ptr () -> Int -> Int -> Int -> String -> IO (Int, Int)
shadowTextAt mem font x y sh s = do
  old <- c_SelectObject mem font
  (tw, th) <- textExtent mem s
  _ <- c_SetTextColor mem tpShadow
  drawText mem (x + sh) (y + sh) s
  _ <- c_SetTextColor mem white
  drawText mem x y s
  _ <- c_SelectObject mem old
  pure (tw, th)

-- | Run @act@ with @font@ selected into @mem@ (restored after).
withFont :: Ptr () -> Ptr () -> IO a -> IO a
withFont mem font act = do
  old <- c_SelectObject mem font
  r <- act
  _ <- c_SelectObject mem old
  pure r

tpShadow :: Word32
tpShadow = rgb 0x08 0x08 0x0C

-- | White at constant alpha @a@ (0..255) over a rect: AlphaBlend from a cached 1x1 white surface.
alphaWhite :: Ptr () -> Int -> Int -> Int -> Int -> Word32 -> IO ()
alphaWhite mem x y w h a = when (w > 0 && h > 0) $ do
  src <- whiteDC mem
  when (src /= nullPtr) $ void $
    c_AlphaBlend mem (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)
                 src 0 0 1 1 (blendConst a)

whiteDC :: Ptr () -> IO (Ptr ())
whiteDC mem = do
  dc <- readIORef gWhiteDC
  if dc /= nullPtr then pure dc else do
    dc'  <- c_CreateCompatibleDC mem
    bmp' <- c_CreateCompatibleBitmap mem 1 1
    if dc' == nullPtr || bmp' == nullPtr then pure nullPtr else do
      _ <- c_SelectObject dc' bmp'
      fillRectC dc' 0 0 1 1 white
      writeIORef gWhiteDC dc'
      pure dc'

-- | BLENDFUNCTION {AC_SRC_OVER, 0, SourceConstantAlpha, AlphaFormat 0} packed little-endian.
blendConst :: Word32 -> Word32
blendConst a = (a .&. 0xFF) `shiftL` 16

tpFonts :: Int -> Int -> IO (Ptr (), Ptr ())
tpFonts namePx subPx = do
  (f1, f2, key) <- readIORef gTpFonts
  let k = namePx * 1000 + subPx
  if f1 /= nullPtr && key == k then pure (f1, f2) else do
    when (f1 /= nullPtr) $ void (c_DeleteObject f1)
    when (f2 /= nullPtr) $ void (c_DeleteObject f2)
    f1' <- mkFontW 700 loadingFace namePx
    f2' <- mkFontW 400 loadingFace subPx
    writeIORef gTpFonts (f1', f2', k)
    pure (f1', f2')

-- ================================================================
-- Artwork loading
-- ================================================================

-- | The splash reuses the SAME asset the teleport screen already renders:
-- assets/opengirl_logo.png, relative to the cwd only (a kit starts in its own folder; run.bat in
-- the repo root). 2026-11-10: no dev-tree fallback, so a kit missing its assets shows it on our boxes too.
loadArt :: IO ()
loadArt = do
  let candidates =
        [ "assets/opengirl_logo.png"
        , "../assets/opengirl_logo.png"
        , "../../assets/opengirl_logo.png"
        ]
  go candidates
  where
    go [] = putStrLn "[SPLASH] artwork not found — showing bar only"
    go (p:ps) = do
      r <- try (readImage p)
      case r of
        Right (Right dyn) -> do
          let img = convertRGBA8 dyn
              iw  = imageWidth img
              ih  = imageHeight img
              src = imageData img
              n   = iw * ih
              -- RGBA -> BGRA, compositing any alpha over the white page so a
              -- transparent PNG matches the mockup's white background.
              bgra = VS.generate (n * 4) $ \i ->
                let px = i `quot` 4
                    ch = i `rem` 4
                    a  = fromIntegral (VS.unsafeIndex src (px * 4 + 3)) :: Int
                    over v = fromIntegral
                               ((fromIntegral v * a + 255 * (255 - a)) `quot` 255) :: Word8
                in case ch of
                     0 -> over (VS.unsafeIndex src (px * 4 + 2))  -- B
                     1 -> over (VS.unsafeIndex src (px * 4 + 1))  -- G
                     2 -> over (VS.unsafeIndex src (px * 4 + 0))  -- R
                     _ -> 255
          bgra `seq` writeIORef gArt (Just (iw, ih, bgra))
          putStrLn ("[SPLASH] artwork " ++ show iw ++ "x" ++ show ih ++ " from " ++ p)
        Right (Left _) -> go ps
        Left (_ :: SomeException) -> go ps

-- ================================================================
-- Window geometry before the world window exists
-- ================================================================

-- | Until the world window exists, cover the primary monitor's work area —
-- which is exactly what SW_SHOWMAXIMIZED will give the world window, so on the
-- maximized arm the handover is seamless (no jump).
-- In windowed mode (owner 09-27): the engine's default windowed rect instead -- 80 % of the work
-- area, centred (VulkanEngine::setWindowed without a saved rect) -- so the loading screen is a
-- window, not a full-screen cover.
initialRect :: Bool -> IO (Int, Int, Int, Int)
initialRect windowed = allocaBytes 16 $ \r -> do
  ok <- c_SystemParametersInfo spiGetWorkArea 0 r 0
  if ok /= 0
    then do
      l <- peekByteOff r 0  :: IO Int32
      t <- peekByteOff r 4  :: IO Int32
      rr <- peekByteOff r 8  :: IO Int32
      bb <- peekByteOff r 12 :: IO Int32
      let ww = fromIntegral (rr - l); wh = fromIntegral (bb - t) :: Int
          cw = ww * 4 `div` 5;        ch = wh * 4 `div` 5
      return $ if windowed
        then (fromIntegral l + (ww - cw) `div` 2, fromIntegral t + (wh - ch) `div` 2, cw, ch)
        else (fromIntegral l, fromIntegral t, ww, wh)
    else do
      w <- c_GetSystemMetricsS 0
      h <- c_GetSystemMetricsS 1
      return (0, 0, fromIntegral w, fromIntegral h)

-- ================================================================
-- Window procedure
-- ================================================================

splashWndProc :: HWND -> UINT -> WPARAM -> LPARAM -> IO LRESULT
splashWndProc hwnd msg wp lp
  | msg == wmEraseBkgnd = return 1          -- we always fully repaint; no flicker
  | msg == wmPaint = do
      (mem, _, _, cw, ch) <- readIORef gSurface
      when (mem /= nullPtr) $ do
        hdc <- c_GetDC hwnd
        when (hdc /= nullPtr) $ do
          _ <- c_BitBlt hdc 0 0 (fromIntegral cw) (fromIntegral ch) mem 0 0 srcCopy
          _ <- c_ReleaseDC hwnd hdc
          return ()
      _ <- c_ValidateRect hwnd nullPtr
      return 0
  | msg == wmClose = return 0               -- the splash closes on its own terms
  | otherwise = defWindowProc hwnd msg wp lp

-- ================================================================
-- Constants
-- ================================================================

rgb :: Word32 -> Word32 -> Word32 -> Word32
rgb r g b = (r .&. 0xFF) .|. ((g .&. 0xFF) `shiftL` 8) .|. ((b .&. 0xFF) `shiftL` 16)

wsPopup, wsExTopmost, wsExNoActivate, wsExToolWindow :: Word32
wsPopup        = 0x80000000
wsExTopmost    = 0x00000008
wsExNoActivate = 0x08000000
wsExToolWindow = 0x00000080

swShowNoActivate, swHide :: Int32
swShowNoActivate = 4
swHide = 0

srcCopy :: Word32
srcCopy = 0x00CC0020

stretchHalftone :: Int32
stretchHalftone = 4

transparentBk :: Int32
transparentBk = 1

spiGetWorkArea :: Word32
spiGetWorkArea = 0x0030

hwndTopmost :: HWND
hwndTopmost = intPtrToPtr (-1)

-- | HWND_NOTOPMOST: windowed-mode placement (owner 09-27; ownership keeps it above the viewer).
hwndNoTopmost :: HWND
hwndNoTopmost = intPtrToPtr (-2)

-- | GWLP_HWNDPARENT: for a top-level window this sets its OWNER.
gwlpHwndParent :: Int32
gwlpHwndParent = -8

swpNoSize, swpNoMove :: Word32
swpNoSize = 0x0001
swpNoMove = 0x0002

-- SWP_NOACTIVATE only: we pass HWND_TOPMOST as hWndInsertAfter, so SWP_NOZORDER
-- must NOT be set or the topmost placement would be ignored.
swpNoActivate :: Word32
swpNoActivate = 0x0010

wmPaint, wmEraseBkgnd, wmClose :: UINT
wmPaint      = 0x000F
wmEraseBkgnd = 0x0014
wmClose      = 0x0010

-- ================================================================
-- GDI / User32 FFI
-- ================================================================

foreign import ccall "GetDC"      c_GetDC      :: HWND -> IO (Ptr ())
foreign import ccall "BeginPaint" c_BeginPaint :: HWND -> Ptr () -> IO (Ptr ())
foreign import ccall "EndPaint"   c_EndPaint   :: HWND -> Ptr () -> IO Int32
foreign import ccall "ReleaseDC"  c_ReleaseDC  :: HWND -> Ptr () -> IO Int32
foreign import ccall "ValidateRect" c_ValidateRect :: HWND -> Ptr () -> IO Int32
foreign import ccall "GetWindowRect" c_GetWindowRect :: HWND -> Ptr Int32 -> IO Int32
foreign import ccall "GetClientRect" c_GetClientRectRaw :: HWND -> Ptr Int32 -> IO Int32
foreign import ccall "SetWindowLongPtrW" c_SetWindowLongPtr :: HWND -> Int32 -> IntPtr -> IO IntPtr
foreign import ccall "SetWindowPos" c_SetWindowPos
  :: HWND -> HWND -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO Int32
foreign import ccall "SystemParametersInfoW" c_SystemParametersInfo
  :: Word32 -> Word32 -> Ptr Int32 -> Word32 -> IO Int32
-- [TPMIN 6] msimg32 (opengirlH.cabal extra-libraries). BLENDFUNCTION is a 4-byte struct passed BY VALUE:
-- on x64 it travels as one integer register, so it is packed into a Word32 ('blendConst').
foreign import ccall "AlphaBlend" c_AlphaBlend
  :: Ptr () -> Int32 -> Int32 -> Int32 -> Int32
  -> Ptr () -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO Int32
foreign import ccall "GetSystemMetrics" c_GetSystemMetricsS :: Int32 -> IO Int32

foreign import ccall "CreateCompatibleDC" c_CreateCompatibleDC :: Ptr () -> IO (Ptr ())
foreign import ccall "CreateCompatibleBitmap" c_CreateCompatibleBitmap
  :: Ptr () -> Int32 -> Int32 -> IO (Ptr ())
foreign import ccall "SelectObject" c_SelectObject :: Ptr () -> Ptr () -> IO (Ptr ())
foreign import ccall "DeleteObject" c_DeleteObject :: Ptr () -> IO Int32
foreign import ccall "DeleteDC"     c_DeleteDC     :: Ptr () -> IO Int32
foreign import ccall "BitBlt" c_BitBlt
  :: Ptr () -> Int32 -> Int32 -> Int32 -> Int32 -> Ptr () -> Int32 -> Int32 -> Word32 -> IO Int32
foreign import ccall "SetStretchBltMode" c_SetStretchBltMode :: Ptr () -> Int32 -> IO Int32
foreign import ccall "StretchDIBits" c_StretchDIBits
  :: Ptr () -> Int32 -> Int32 -> Int32 -> Int32
  -> Int32 -> Int32 -> Int32 -> Int32
  -> Ptr () -> Ptr Word8 -> Word32 -> Word32 -> IO Int32
foreign import ccall "CreateSolidBrush" c_CreateSolidBrush :: Word32 -> IO (Ptr ())
foreign import ccall "FillRect" c_FillRect :: Ptr () -> Ptr Int32 -> Ptr () -> IO Int32
foreign import ccall "CreateRoundRectRgn" c_CreateRoundRectRgn
  :: Int32 -> Int32 -> Int32 -> Int32 -> Int32 -> Int32 -> IO (Ptr ())
foreign import ccall "FillRgn" c_FillRgn :: Ptr () -> Ptr () -> Ptr () -> IO Int32
foreign import ccall "SelectClipRgn" c_SelectClipRgn :: Ptr () -> Ptr () -> IO Int32
foreign import ccall "CreateFontW" c_CreateFont
  :: Int32 -> Int32 -> Int32 -> Int32 -> Int32
  -> Word32 -> Word32 -> Word32 -> Word32
  -> Word32 -> Word32 -> Word32 -> Word32 -> Ptr CWchar -> IO (Ptr ())
foreign import ccall "SetTextColor" c_SetTextColor :: Ptr () -> Word32 -> IO Word32
foreign import ccall "SetBkMode"    c_SetBkMode    :: Ptr () -> Int32 -> IO Int32
foreign import ccall "TextOutW"     c_TextOut      :: Ptr () -> Int32 -> Int32 -> Ptr CWchar -> Int32 -> IO Int32
foreign import ccall "GetTextExtentPoint32W" c_GetTextExtent
  :: Ptr () -> Ptr CWchar -> Int32 -> Ptr Int32 -> IO Int32
