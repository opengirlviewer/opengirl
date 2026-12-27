{-# LANGUAGE OverloadedStrings #-}
-- | map-teleport-selftest (lane-NET, 2026-12-24): a teleport to a region known only by name.
--
-- THE FAULT (read 12-24, in 0.7.3 too): /tp Name, a place link, a teleport-history row, a favorite and /back ask the
-- map where the region is and leave a wish. It had no end: one lost packet and nothing happened, nothing was said, and
-- the wish stayed. A later look at that region on the map brought the answer, and it teleported the user by itself. A
-- second teleport did not clear the wish either.
--
-- PATH: the real handlers ('handleChatInput', 'handleUIEvents') on a real GUIState, the real 'takeMapTeleport' for a
-- map answer and the real teleport controller with the hooks OpenGirl.hs gives it. The ViewerActions stub records every
-- map question and every teleport. Not reached here: the lines in CallbackWiring.hs and OpenGirl.hs that call these
-- (they need a live session). Time is not waited for: the wish is made older ('age').
--
-- --neg-old-rule = the same checks with the rule as it was: no end, no second question, no hooks. It must FAIL
-- C-ask-again, D-notice, E-late-answer-stays, F-second-teleport, G-arrival, H-crossing, I-map-closed.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless, when)
import Data.IORef
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive,
                         withCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stdout)

import qualified Viewer.GUI.EventHandlers as EH
import Viewer.GUI.MapTeleport
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState (..), Landmark (..), MapWish (..), TeleportEntry (..), ToastNotification (..),
                              WorldMapState (..), mapWishPlace, newGUIStateWith)
import qualified Viewer.GUI.WidgetIds as W
import Viewer.TeleportHandler (TeleportRetryController, newTeleportRetryController, teleportRequestSucceeded,
                               teleportRetryWithHooks, teleportStartRequest)
import Viewer.UITypes (UIEvent (..))

data Rig = Rig
  { rOld   :: Bool
  , rGs    :: GUIState
  , rVa    :: EH.ViewerActions
  , rCtrl  :: TeleportRetryController
  , rMoves :: IORef [String]
  , rAsks  :: IORef [String]
  }

newRig :: Bool -> IO Rig
newRig old = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  moves <- newIORef []
  asks <- newIORef []
  plain <- newTeleportRetryController (pure True) (\_ _ -> pure ())
  let ctrl | old = plain
           | otherwise = teleportRetryWithHooks (dropMapTeleport (gsWorldMap gs)) (dropMapTeleportMoved gs) plain
      note s = modifyIORef' moves (++ [s])
      va = EH.ViewerActions
        { EH.vaTeleportToRegion = \_ _ _ _ -> teleportStartRequest ctrl (note "region")
        , EH.vaTeleportLocal = \_ _ _ -> teleportStartRequest ctrl (note "local")
        , EH.vaTeleportHome = teleportStartRequest ctrl (note "home")
        , EH.vaTeleportLandmark = \_ -> teleportStartRequest ctrl (note "landmark")
        , EH.vaSearchMapName = \s -> modifyIORef' asks (++ [s])
        }
  pure (Rig old gs va ctrl moves asks)

wishRef :: Rig -> IORef (Maybe MapWish)
wishRef = wmsPendingTeleport . gsWorldMap . rGs

typed :: Rig -> String -> IO ()
typed r = EH.handleChatInput (rGs r) (rVa r) "Synthetic Tester"

-- | Let the standing wish be s seconds older.
age :: Rig -> Double -> IO ()
age r s = modifyIORef' (wishRef r) (fmap (\w -> w { mwAskedAt = mwAskedAt w - s }))

-- | One frame without input (the clock is looked at in 'handleUIEvents'; the old rule never looked).
frame :: Rig -> IO ()
frame r = unless (rOld r) $ EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" []

-- | A map answer naming these regions, as the callback handles it: only a match teleports.
answer :: Rig -> [T.Text] -> IO ()
answer r names
  | rOld r = do
      now <- maybe 0 mwAskedAt <$> readIORef (wishRef r)
      atomicModifyIORef' (wishRef r) (mapWishTake now id names) >>= go
  | otherwise = takeMapTeleport (gsWorldMap (rGs r)) id names >>= go
  where
    go a = case a of
      WishGo w name -> teleportStartRequest (rCtrl r) $
        modifyIORef' (rMoves r) (++ ["map " ++ T.unpack name ++ " " ++ show (mwX w, mwY w, mwZ w)])
      _ -> pure ()

toasts :: Rig -> IO [T.Text]
toasts r = map tnMessage <$> readIORef (gsToasts (rGs r))

type Check = String -> Bool -> IO ()

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  old <- elem "--neg-old-rule" <$> getArgs
  tmp <- getTemporaryDirectory
  let scratch = tmp </> "map-teleport-selftest-scratch"
  createDirectoryIfMissing True scratch
  passed <- newIORef (0 :: Int)
  failed <- newIORef (0 :: Int)
  let check :: Check
      check name ok = do
        modifyIORef' (if ok then passed else failed) (+ 1)
        putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
        hFlush stdout
  withCurrentDirectory scratch $ do
    doors old check
    rules old check
  removeDirectoryRecursive scratch
  p <- readIORef passed
  f <- readIORef failed
  putStrLn ("MAP-TELEPORT-SELFTEST: passed=" ++ show p ++ " failed=" ++ show f)
  hFlush stdout
  when (f /= 0) exitFailure

-- | Every way to ask for a region by name: one map question, one wish with the right place, no teleport yet.
doors :: Bool -> Check -> IO ()
doors old check = forM_ cases $ \(name, wantPlace, act) -> do
  r <- newRig old
  act r
  w <- readIORef (wishRef r)
  asks <- readIORef (rAsks r)
  moves <- readIORef (rMoves r)
  let (region, _, _, _) = wantPlace
  check ("A-door-" ++ name ++ " " ++ show (fmap mapWishPlace w, asks, moves))
    (fmap mapWishPlace w == Just wantPlace && fmap mwAsks w == Just 1 && asks == [T.unpack region] && null moves)
  where
    there = ("Far Away", 10, 20, 30) :: (T.Text, Float, Float, Float)
    entry n = TeleportEntry { teRegion = n, teX = 10, teY = 20, teZ = 30, teTime = "12:00" }
    cases =
      [ ("tp-name", ("Far Away", 128, 128, 30), \r -> typed r "/tp Far Away")
      , ("place-link", there, \r -> typed r "/tp secondlife://Far%20Away/10/20/30")
      , ("history", there, \r -> do
          writeIORef (gsTPHistPick (rGs r)) (Just (entry "Far Away"))
          EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" [ButtonClicked (fromIntegral W.tpHistTeleport)])
      , ("favorite", there, \r -> do
          writeIORef (gsFavorites (rGs r)) [Landmark "Pinned" "Far Away" 10 20 30 ""]
          EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" [ButtonClicked 24000])
      , ("back", there, \r -> do
          writeIORef (gsTeleportHistory (rGs r)) (Seq.fromList [entry "Far Away", entry "Here"])
          typed r "/back")
      ]

rules :: Bool -> Check -> IO ()
rules old check = do
  -- B: the answer in time teleports once, to the place asked for, and a second copy of it does nothing.
  do r <- newRig old
     typed r "/tp Far Away"
     age r 3
     frame r
     answer r ["Far Away"]
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     asks <- readIORef (rAsks r)
     check ("B-answer-in-time " ++ show (moves, asks))
       (moves == ["map Far Away (128.0,128.0,30.0)"] && length asks == 1)
  -- B2: an answer about other regions first, then the right one.
  do r <- newRig old
     typed r "/tp Far Away"
     answer r ["Elsewhere", "Nowhere"]
     m1 <- readIORef (rMoves r)
     answer r ["Far Away"]
     m2 <- readIORef (rMoves r)
     check ("B-other-region-first " ++ show (m1, m2)) (null m1 && length m2 == 1)
  -- C: after 4 s the map is asked once more, only once, and an answer to that still teleports.
  do r <- newRig old
     typed r "/tp Far Away"
     frame r
     a0 <- readIORef (rAsks r)
     age r 4.5
     frame r >> frame r >> frame r
     a1 <- readIORef (rAsks r)
     check ("C-ask-again " ++ show (a0, a1)) (a0 == ["Far Away"] && a1 == ["Far Away", "Far Away"])
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     check ("C-second-answer-teleports " ++ show moves) (length moves == 1)
  -- D: after 10 s the wish is over and the user is told, once, with the region's name.
  do r <- newRig old
     typed r "/tp Far Away"
     age r 10.5
     frame r >> frame r
     w <- readIORef (wishRef r)
     ts <- toasts r
     check ("D-notice " ++ show ts) (w == Nothing && ts == [mapWishGaveUpText "Far Away"])
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     check ("E-late-answer-stays " ++ show moves) (null moves)
  -- E2: the late answer comes before the next frame has looked at the clock (a long frame).
  do r <- newRig old
     typed r "/tp Far Away"
     age r 10.5
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     frame r
     ts <- toasts r
     check ("E-late-answer-before-the-frame " ++ show (moves, ts)) (null moves && ts == [mapWishGaveUpText "Far Away"])
  -- F: every other teleport ends the wish, without a word; the answer after it does nothing.
  forM_ [ ("home", \r -> EH.vaTeleportHome (rVa r))
        , ("landmark", \r -> EH.vaTeleportLandmark (rVa r) undefinedLandmark)
        , ("local", \r -> EH.vaTeleportLocal (rVa r) 1 2 3)
        , ("region", \r -> EH.vaTeleportToRegion (rVa r) 0 1 2 3) ] $ \(name, act) -> do
     r <- newRig old
     typed r "/tp Far Away"
     act r
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     ts <- toasts r
     check ("F-second-teleport-" ++ name ++ " " ++ show moves) (moves == [name] && null ts)
  -- F2: a second name replaces the first, with a clock of its own.
  do r <- newRig old
     typed r "/tp Far Away"
     age r 9
     typed r "/tp Other Place"
     age r 3
     frame r
     answer r ["Far Away"]
     m1 <- readIORef (rMoves r)
     answer r ["Other Place"]
     m2 <- readIORef (rMoves r)
     check ("F-second-name " ++ show (m1, m2)) (null m1 && m2 == ["map Other Place (128.0,128.0,30.0)"])
  -- G: an arrival (a teleport begun before the wish, or one we did not ask for) ends it, and the user is told.
  do r <- newRig old
     typed r "/tp Far Away"
     teleportRequestSucceeded (rCtrl r)
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     ts <- toasts r
     check ("G-arrival " ++ show (moves, ts)) (null moves && ts == [mapWishMovedText "Far Away"])
     teleportRequestSucceeded (rCtrl r)
     ts2 <- toasts r
     check "G-arrival-without-a-wish-says-nothing" (ts2 == ts)
  -- H: a region crossing (what the event queue callback calls).
  do r <- newRig old
     typed r "/tp Far Away"
     unless old $ dropMapTeleportMoved (rGs r)
     answer r ["Far Away"]
     moves <- readIORef (rMoves r)
     check ("H-crossing " ++ show moves) (null moves)
  -- J: names that only contain the text never teleport, and end the wish.
  do r <- newRig old
     typed r "/tp Far"
     answer r ["Far Away"]
     w <- readIORef (wishRef r)
     moves <- readIORef (rMoves r)
     check ("J-similar-name-only " ++ show moves) (null moves && w == Nothing)
  -- I: the map window is closed in all of the above; here with the wish past its end and nothing else going on.
  do r <- newRig old
     typed r "/tp Far Away"
     age r 60
     frame r
     w <- readIORef (wishRef r)
     check "I-map-closed" (w == Nothing)
  where undefinedLandmark = error "the stub never looks at the landmark id"
