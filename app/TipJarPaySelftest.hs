{-# LANGUAGE OverloadedStrings #-}
-- | tipjar-pay-selftest: one click on a tip jar opens our Pay window (Duet 81, owner bug 12-13: it opened the object's menu),
-- and that click, its double click, a queued click, a freeze or a second jar never pays by accident (lane-NET, 12-25).
--
-- The world click's decision chain with the real pieces (no network):
--   'clickDispatch' -> 'payTargetIsPrim' -> 'openPayForClickedObject' (what OpenGirl.hs's caPay runs) on a real GUIState,
--   'renderPayDialog' for each picture, 'handleUIEvents' for each click, 'guiApplyPayPrice' for the jar's reply,
--   'guiSetPayDialogName' for its name. vaSendPay only writes down who would get how much.
--
-- D rows  what a click opens.   P rows  what pays, and what must not.
-- A click here is the bare event (ButtonClicked), also for a button that is drawn grey: the engine would not send it, a click
-- that was still in the queue could.
-- The rows P1, P2, P5, P6, P8, P9 and P10 must be red when the guards are taken out (red twin: the note of the commit).
-- Exit 0 = PASS.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, replicateM_, unless, void)
import Data.IORef
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import LLCommon.UUID (LLUUID, uuidFromString, uuidToString)
import qualified Viewer.GUI.EventHandlers as EH
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState (..), PayDialogData (..), guiApplyPayPrice, guiOpenPayDialog, guiSetPayDialogName,
                              newGUIStateWith)
import Viewer.GUI.Panels (renderPayDialog)
import qualified Viewer.PayPrice as PayPrice
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UITypes (UICmd (..), UIEvent (..))
import Viewer.WorldClick (ClickAct (..), clickDispatch, clickDispatchPayAsMenu, payTargetIsPrim)

uid :: String -> LLUUID
uid s = fromMaybe (error ("bad uuid " ++ s)) (uuidFromString s)

jarA, jarB, childPrim, touchBox, someoneElse :: LLUUID
jarA        = uid "11111111-2222-3333-4444-555555555555"
jarB        = uid "22222222-3333-4444-5555-666666666666"
childPrim   = uid "66666666-7777-8888-9999-aaaaaaaaaaaa"
touchBox    = uid "bbbbbbbb-cccc-dddd-eeee-ffffffffffff"
someoneElse = uid "01234567-89ab-cdef-0123-456789abcdef"

data Rig = Rig
  { rGs     :: GUIState
  , rVa     :: EH.ViewerActions
  , rPaid   :: IORef [(LLUUID, Bool, Int)]   -- ^ whom, a person?, how much: oldest first
  , rPrices :: IORef [LLUUID]
  , rProps  :: IORef [LLUUID]
  , rMenus  :: IORef Int
  , rTouch  :: IORef [LLUUID]
  }

newRig :: IO Rig
newRig = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  setInputBuf 17050 ""
  paid <- newIORef []
  prices <- newIORef []
  props <- newIORef []
  menus <- newIORef 0
  touches <- newIORef []
  let va = EH.ViewerActions
        { EH.vaRequestPayPrice = \u -> modifyIORef' prices (++ [u])
        , EH.vaSendPay = \u isAv amt -> modifyIORef' paid (++ [(u, isAv, amt)])
        }
  pure (Rig gs va paid prices props menus touches)

-- | One left click on the clicked prim (own action + flags), with its root (id, action, flags) when it is a child.
-- Mirrors worldClickAction's case on the act, routing to the same handlers OpenGirl.hs installs.
clickWith :: (Word8 -> Word32 -> Maybe (Word8, Word32) -> ClickAct)
          -> Rig -> (LLUUID, Word8, Word32) -> Maybe (LLUUID, Word8, Word32) -> IO ClickAct
clickWith dispatch r (pid, pca, pfl) mRoot = do
  let act = dispatch pca pfl (fmap (\(_, a, f) -> (a, f)) mRoot)
      rootId = maybe pid (\(i, _, _) -> i) mRoot
  case act of
    ActPay   -> EH.openPayForClickedObject (rGs r) (rVa r) (\u -> modifyIORef' (rProps r) (++ [u]))
                  (if payTargetIsPrim pca then pid else rootId)
    ActMenu  -> modifyIORef' (rMenus r) (+ 1)
    ActTouch -> modifyIORef' (rTouch r) (++ [pid])
    _        -> pure ()
  pure act

-- | A click on a tip jar in the world.
jar :: Rig -> LLUUID -> IO ()
jar r u = void (clickWith clickDispatch r (u, 3, 0x10000000) Nothing)

-- | The jar's PayPriceReply: L$25 in the box and these four buttons. False = the open window did not want it.
reply :: Rig -> LLUUID -> [Int] -> IO Bool
reply r u amounts = guiApplyPayPrice (rGs r) (PayPrice.PayPrice u 25 amounts)

usual :: [Int]
usual = [1, 5, 10, 2000]

-- | One picture.
picture :: Rig -> IO [UICmd]
picture r = renderPayDialog (rGs r)

-- | Somebody looks at the window for over a second: a picture every quarter of a second.
look :: Rig -> IO ()
look r = picture r >> replicateM_ 4 (threadDelay 260000 >> picture r)

press :: Rig -> [Word32] -> IO ()
press r ids = EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" (map ButtonClicked ids)

payBox, yes, five, twoThousand :: Word32
payBox = 17000
yes = 17002
five = 17011
twoThousand = 17013

-- | Every button of the Pay window that can pay.
paying :: [Word32]
paying = payBox : yes : [17010 .. 17014]

payWindow :: Rig -> IO (Maybe PayDialogData)
payWindow r = readIORef (gsPayDialog (rGs r))

target :: Rig -> IO (Maybe LLUUID)
target r = fmap pdTargetUUID <$> payWindow r

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  tally <- newIORef (0 :: Int, 0 :: Int)
  let chk name ok = do
        putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
        modifyIORef' tally (\(p, n) -> (if ok then p + 1 else p, n + 1))
      paidIs r name want = readIORef (rPaid r) >>= \got ->
        chk (name ++ "; got " ++ show [ (take 8 (uuidToString u), isAv, amt) | (u, isAv, amt) <- got ]) (got == want)

  -- D1: a tip jar (root prim, its own action PAY, scripted money handler bit only), first seen
  r <- newRig
  act <- clickWith clickDispatch r (jarA, 3, 0x10000000) Nothing
  pw <- payWindow r
  prices <- readIORef (rPrices r)
  props <- readIORef (rProps r)
  menus <- readIORef (rMenus r)
  chk "D1 pay object -> ActPay" (act == ActPay)
  chk "D1 Pay window open for THAT object id" (fmap pdTargetUUID pw == Just jarA)
  chk "D1 it is an object's Pay window (waits for the object's amounts)"
      (fmap pdIsAvatar pw == Just False && fmap pdAwaitingPrice pw == Just True)
  chk "D1 first seen: placeholder name" (fmap pdTargetName pw == Just "(unknown)")
  chk "D1 pay amounts asked once, for that id" (prices == [jarA])
  chk "D1 properties asked once, for that id" (props == [jarA])
  chk "D1 the menu did NOT open" (menus == 0)
  paidIs r "D1 the click paid nothing" []
  guiSetPayDialogName (rGs r) (uuidToString jarA) "Tip Jar"
  pw2 <- payWindow r
  chk "D1 the properties reply names it" (fmap pdTargetName pw2 == Just "Tip Jar")
  guiSetPayDialogName (rGs r) (uuidToString touchBox) "Other Thing"
  guiSetPayDialogName (rGs r) (uuidToString jarA) "Renamed Later"
  pw3 <- payWindow r
  chk "D1 another object's reply / a second reply change nothing" (fmap pdTargetName pw3 == Just "Tip Jar")

  -- D2: the name is already known -> it shows at once
  r2 <- newRig
  modifyIORef' (gsObjectNames (rGs r2)) (Map.insert (uuidToString jarA) "Tip Jar")
  jar r2 jarA
  pwk <- payWindow r2
  chk "D2 a known name shows straight away" (fmap pdTargetName pwk == Just "Tip Jar")

  -- D3: a child prim (action 0, no handler) of a PAY root pays the ROOT; a prim with its own PAY pays itself
  r3 <- newRig
  _ <- clickWith clickDispatch r3 (childPrim, 0, 0) (Just (jarA, 3, 0x10000000))
  t3 <- target r3
  chk "D3 child of a PAY root pays the root" (t3 == Just jarA)
  r4 <- newRig
  _ <- clickWith clickDispatch r4 (childPrim, 3, 0) (Just (jarA, 0, 0))
  t4 <- target r4
  chk "D3 a prim with its own PAY pays itself" (t4 == Just childPrim)

  -- D4: a touch object still touches; the old table opens the menu for a jar (this IS the bug)
  r5 <- newRig
  actT <- clickWith clickDispatch r5 (touchBox, 0, 0x80) Nothing
  t5 <- target r5
  ts <- readIORef (rTouch r5)
  chk "D4 a touch object still touches, no Pay window" (actT == ActTouch && ts == [touchBox] && isNothing t5)
  r7 <- newRig
  actN <- clickWith clickDispatchPayAsMenu r7 (jarA, 3, 0x10000000) Nothing
  t7 <- target r7
  mn <- readIORef (rMenus r7)
  chk "D4 NEGCTRL old table: menu, no Pay window" (actN == ActMenu && mn == 1 && isNothing t7)

  -- D5: a late name never renames a person's window
  r6 <- newRig
  jar r6 jarA
  guiOpenPayDialog (rGs r6) someoneElse "A Person" True
  guiSetPayDialogName (rGs r6) (uuidToString jarA) "Tip Jar"
  pwp <- payWindow r6
  chk "D5 a late reply never renames someone else's window"
      (fmap pdTargetName pwp == Just "A Person" && fmap pdTargetUUID pwp == Just someoneElse)

  -- P1: the double click. The jar's reply is there at once, the window stands under the mouse, the second half lands on a
  -- button: before the first picture, right after it, and with a freeze of over a second between the halves.
  p1 <- newRig
  jar p1 jarA
  took1 <- reply p1 jarA usual
  press p1 paying
  chk "P1 the reply filled the window" took1
  paidIs p1 "P1 a click before the first picture pays nothing" []
  first <- picture p1
  chk "P1 witness: the L$5 button and the Pay button are drawn, grey"
    (and [ or [ i == b | ButtonWaiting i _ _ <- first ] | b <- [five, payBox] ])
  press p1 paying
  paidIs p1 "P1 the second half of a double click pays nothing" []

  -- P2: the freeze
  p2 <- newRig
  jar p2 jarA
  _ <- reply p2 jarA usual
  _ <- picture p2
  threadDelay 1300000
  press p2 paying
  _ <- picture p2
  press p2 paying
  paidIs p2 "P2 a freeze of 1.3 s inside the double click is no reading time: nothing paid" []

  -- P3: somebody who has read it pays once, also with a double click
  p3 <- newRig
  jar p3 jarA
  _ <- reply p3 jarA usual
  look p3
  press p3 [five, five]
  paidIs p3 "P3 after reading, a double click on L$5 pays that jar once" [(jarA, False, 5)]
  t3b <- target p3
  chk "P3 the window is closed after it" (isNothing t3b)

  -- P4, P5: the double click on L$5 went through the closed window onto the jar behind it, before another picture
  jar p3 jarA
  again <- reply p3 jarA usual
  _ <- picture p3
  chk "P4 a click on the jar after a payment opens the window anew" again
  press p3 paying
  paidIs p3 "P5 opened again at once, its buttons start from 0: not paid a second time" [(jarA, False, 5)]

  -- P6: a second jar while the first one's buttons already count
  p6 <- newRig
  jar p6 jarA
  _ <- reply p6 jarA usual
  look p6
  jar p6 jarB
  press p6 paying
  paidIs p6 "P6 clicks meant for jar A after a click on jar B pay nobody (no amounts yet)" []
  lateA <- reply p6 jarA [3, 3, 3, 3]
  guiSetPayDialogName (rGs p6) (uuidToString jarA) "Jar A"
  wB <- payWindow p6
  chk "P7 a late price and a late name of jar A don't touch the window of jar B"
    (not lateA && fmap (\d -> (pdTargetUUID d, pdTargetName d, pdAwaitingPrice d, pdButtons d)) wB
                    == Just (jarB, "(unknown)", True, []))
  _ <- reply p6 jarB usual
  press p6 paying
  _ <- picture p6
  press p6 paying
  paidIs p6 "P6 the same amount for jar B is a new button: nobody paid at once" []
  look p6
  press p6 [five]
  paidIs p6 "P6 after reading, jar B gets it and jar A nothing" [(jarB, False, 5)]

  -- P8: another click on the jar whose window is open
  p8 <- newRig
  jar p8 jarA
  _ <- reply p8 jarA usual
  _ <- picture p8
  setInputBuf 17050 "40"
  _ <- picture p8
  jar p8 jarA
  _ <- picture p8
  box <- getInputBuf 17050
  w8 <- payWindow p8
  asked8 <- readIORef (rPrices p8)
  chk ("P8 a second click on the same jar keeps the window and the typed amount; got " ++ show (box, length asked8))
    (box == "40" && fmap pdAwaitingPrice w8 == Just False && fmap pdShownPay w8 == Just (Just 40) && asked8 == [jarA])

  -- P9, P10: "Pay L$2000 to X?" stands
  p9 <- newRig
  jar p9 jarA
  _ <- reply p9 jarA usual
  look p9
  press p9 [twoThousand]
  w9 <- payWindow p9
  chk "P9 witness: L$2000 asks first" (fmap pdAsk w9 == Just (Just 2000))
  jar p9 jarB
  jar p9 jarA
  w9b <- payWindow p9
  chk "P9 a click on either jar leaves the question as it is"
    (fmap (\d -> (pdTargetUUID d, pdAsk d)) w9b == Just (jarA, Just 2000))
  _ <- picture p9
  press p9 paying
  paidIs p9 "P10 a yes in the same instant pays nothing" []
  look p9
  press p9 [yes, yes]
  paidIs p9 "P10 after reading, the yes pays the jar that was asked about, once" [(jarA, False, 2000)]

  -- P11: Enter in the amount box. Space and Enter on a button come as a click: P1, P2.
  p11 <- newRig
  jar p11 jarA
  _ <- reply p11 jarA usual
  _ <- picture p11
  let enter = EH.handleUIEvents (rGs p11) (rVa p11) "Synthetic" "Tester" [TextChanged 17050]
  enter
  look p11
  enter
  t11 <- target p11
  paidIs p11 "P11 Enter in the amount box pays nothing, at once and later" []
  chk "P11 the window still stands" (t11 == Just jarA)

  -- P12: a jar that never sent its amounts can be asked again by a click
  p12 <- newRig
  jar p12 jarA
  modifyIORef' (gsPayDialog (rGs p12)) (fmap (\d -> d { pdAwaitingPrice = False, pdNoReply = True }))
  jar p12 jarA
  w12 <- payWindow p12
  asked12 <- readIORef (rPrices p12)
  chk "P12 after \"didn't send its pay amounts\" a click asks the jar anew"
    (fmap (\d -> (pdAwaitingPrice d, pdNoReply d)) w12 == Just (True, False) && asked12 == [jarA, jarA])

  -- P13: Cancel is there in the first picture and pays nothing
  p13 <- newRig
  jar p13 jarA
  c13 <- picture p13
  forM_ [ i | Button i "Cancel" <- c13 ] $ \i -> press p13 [i]
  t13 <- target p13
  chk "P13 Cancel closes the window in its first picture" (isNothing t13)
  paidIs p13 "P13 Cancel pays nothing" []

  (passed, rows) <- readIORef tally
  putStrLn ("tipjar-pay-selftest: " ++ (if passed == rows then "PASS " else "FAIL ") ++ show passed ++ " of " ++ show rows)
  unless (passed == rows) exitFailure
