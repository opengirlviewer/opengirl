{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless)
import qualified Data.ByteString as B
import Data.List (nub)
import Data.Aeson (eitherDecodeStrict')
import Foreign (withArray, castPtr, sizeOf)
import System.Environment (getArgs)
import System.Exit (exitSuccess)
import Text.Read (readMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import Data.Time.Clock (UTCTime(..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import Viewer.GUI.StatusBar
import Viewer.UITypes

check :: Bool -> String -> IO ()
check ok why = unless ok (error why)

now :: UTCTime
now = UTCTime (fromGregorian 2026 10 8) (3 * 3600 + 42 * 60)
empty :: StatusSnapshot
empty = StatusSnapshot True "" "" now Nothing Nothing Nothing Nothing Nothing Nothing False False 0 0 0 Nothing Nothing Nothing Nothing Nothing Nothing
live :: StatusSnapshot
live = empty { statusRegion = "Nightfall Souls", statusParcel = "Gallery"
             , statusStarted = Just (addUTCTime (-4500) now)
             , statusFps = Just 59.6, statusFrameMs = Just 16.7, statusObjects = Just 4082
             , statusNearby = Just 7, statusDrawDistance = Just 128
             , statusPending = 2, statusHistory = 15, statusUnread = 4 }

view :: StatusSnapshot -> [UICmd]
view = statusLegacyCommands 1 1440 32 -- accepted295 compatibility oracle

texts :: [UICmd] -> [T.Text]
texts commands = [label | Kit op _ label _ _ _ <- commands,
                         op == KitStatusText || op == KitStatusButton]
actions :: [UICmd] -> [Word]
actions commands = [fromIntegral wid | Kit KitStatusButton wid _ _ _ _ <- commands]

main :: IO ()
main = do
 OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
 args <- getArgs
 case args of
  ["--emit-status-commands",mode,path,scaleText,widthText,out] -> do
   scale <- maybe (error "scale") pure (readMaybe scaleText)
   width <- maybe (error "width") pure (readMaybe widthText)
   bytes <- B.readFile path
   check (B.length bytes<=16384) "bounded snapshot"
   snapshot <- either error pure (eitherDecodeStrict' bytes)
   emit <- case mode of
     "before" -> pure statusLegacyCommands
     "after" -> pure statusCommands
     _ -> error "before or after required"
   let raw=map cmdToRaw (emit scale width 35 snapshot)
   withArray raw $ \ptr -> B.packCStringLen(castPtr ptr,length raw*sizeOf(undefined::UICmdRaw)) >>= B.writeFile out
   exitSuccess
  [] -> pure ()
  _ -> error "invalid status selftest arguments"
 check (null (view live { statusHasSession = False })) "pre-session never emits a status window or world controls"
 check (null (statusCommands 1 0 0 live)) "unavailable viewport emits no window"
 check (not (statusSessionKnown "") && not (statusSessionKnown "00000000-0000-0000-0000-000000000000")
        && not (statusSessionKnown "not-a-session")
        && statusSessionKnown "01234567-89ab-cdef-0123-456789abcdef") "session availability comes from a valid non-nil agent identity"
 check (statusNearbyCount 0 (-1) == Nothing && statusNearbyCount 7 (-1) == Just 7
        && statusNearbyCount 0 0 == Just 0) "unknown nearby and a known zero remain distinct"
 let unavailable = texts (view empty)
 check (unavailable == ["OpenGirl","03:42 UTC","HUDs on","Text on","Alerts"])
       "unavailable metrics/location/session are omitted; UTC is honestly labelled"
 check (actions (view empty) == [7058,7017,7018,7059]) "unknown location owns no SLURL, Home or draw-distance actions"
 let measuredZero = empty { statusObjects = Just 0, statusNearby = Just 0 }
 check (all (`elem` texts (view measuredZero)) ["0 obj","0 nearby"]) "measured zeros remain visible"
 let actual = texts (view live)
 check (all (`elem` actual) ["Nightfall Souls","Gallery","Session 1h 15m","60 fps","16.7 ms",
                             "4082 obj","7 nearby","DD 128 m","Alerts 2","IM 4"]) "view retains actual source values"
 check (actions (view live) == [7058,7013,7014,7017,7018,7016,7010,7059]) "world actions retain existing IDs; status panel toggles use dedicated IDs"
 check (nub (actions (view live)) == actions (view live)) "each control owns one distinct ID"
 check ("2 pending; 15 in notification history" `elem` [t | Tooltip t <- view live])
       "pending count and history count are not added or confused with unread"
 check (7016 `notElem` actions (view live { statusRegion = " \n\t " })
        && 7010 `notElem` actions (view live { statusRegion = "" }))
       "parcel alone cannot enable location actions"
 check (7013 `notElem` actions (view live { statusDrawDistance = Just 16 })
        && 7014 `elem` actions (view live { statusDrawDistance = Just 16 })
        && 7014 `notElem` actions (view live { statusDrawDistance = Just 256 })
        && 7013 `elem` actions (view live { statusDrawDistance = Just 256 }))
       "draw-distance endpoints have no dead action"
 forM_ [0,-1,0/0,1/0,-1/0] $ \bad -> do
   let invalid = empty { statusFps = Just bad, statusFrameMs = Just bad, statusDrawDistance = Just bad }
   check (texts (view invalid) == unavailable) "invalid samples cannot appear as zero, NaN or fabricated readings"
 check (texts (view empty { statusObjects = Just (-1), statusNearby = Just (-1) }) == unavailable)
       "negative unknown counts are omitted"
 forM_ [False,True] $ \huds -> forM_ [False,True] $ \hiddenText -> do
   let labels = texts (view empty { statusHudsHidden = huds, statusTextHidden = hiddenText })
   check ((if huds then "HUDs off" else "HUDs on") `elem` labels
          && (if hiddenText then "Text off" else "Text on") `elem` labels)
         "toggle labels reflect each actual independent Boolean"
 check (statusSessionLabel now (addUTCTime (-59) now) == Just "Session 0h 0m"
        && statusSessionLabel now (addUTCTime (-60) now) == Just "Session 0h 1m"
        && statusSessionLabel now (addUTCTime (-90061) now) == Just "Session 25h 1m"
        && statusSessionLabel now (addUTCTime 1 now) == Nothing)
       "session duration floors elapsed minutes, spans dates and omits future start"
 let midnight = empty { statusNow = UTCTime (fromGregorian 2026 10 9) 0 }
 check ("00:00 UTC" `elem` texts (view midnight)) "clock remains UTC across midnight"
 forM_ [0.5,1,1.5,2,3] $ \scale -> forM_ [320,660,1040,1440] $ \width -> do
   let longName = T.replicate 200 "\x6771\x4eac"
       commands = statusCommands scale width 32 live { statusRegion = longName, statusParcel = "A long parcel name" }
       wire = map cmdToRaw commands
       placements = [(x,y) | SetWindowPosAlways x y <- commands]
       sizes = [(w,h) | SetWindowSizeAlways w h <- commands]
   check (placements == [(0,32)] && sizes == [(width,0)]) "bar anchors below menu and asks native kit to measure wrapped height"
   check (null [() | SameLineAt _ <- commands]) "absolute horizontal slots cannot overlap wrapped controls"
   check (all ((<=127) . B.length . crText) wire) "every status wire payload is bounded"
   check (all (\r -> case E.decodeUtf8' (crText r) of Right _ -> True; _ -> False) wire)
         "long Unicode location remains valid UTF-8 across the wire"
   check (any (\label -> case T.stripSuffix "\x2026" label of
                  Just prefix -> prefix `T.isPrefixOf` longName && T.length prefix > 28
                  Nothing -> False) [label | Tooltip label <- commands])
         "long tooltips retain an original prefix and visibly mark truncation"
   let firstReserve = statusDockReserve True scale 0
       wrapped = 2.5 * firstReserve + 0.25
       reserve = statusDockReserve True scale wrapped
       panelTop = 32 + reserve
   check (firstReserve >= 30*scale && reserve == firstReserve && panelTop == 32 + firstReserve)
         "fixed one-row reserve ignores obsolete multiline measurements"
   check (statusDockReserve False scale wrapped == 0) "hiding status immediately releases the complete wrapped reserve"
 check (statusDockReserve True 2 (0/0) == 60
        && statusDockReserve True 2 (-50) == 60
        && statusScale (1/0) == 1) "invalid native heights/preferences cannot corrupt docking"
 check (length [() | EndWindow <- view live] == 1
        && length [() | Kit KitStatusEnd _ _ _ _ _ <- view live] == 1)
       "one status window balances its style scope"
 let modern x = statusCommands 1 1440 35 x
     mtexts x = texts (modern x)
     mbuttons x = [(wid,label,on,icon,badge) | Kit KitStatusButton wid label on icon badge <- modern x]
     measured = live {statusPosition=Just(183,68,25),statusMaturity=Just 42,
       statusBalance=Just 0,statusSimFps=Just 45,statusMusicMuted=Just True}
 check (all (`elem` mtexts measured) ["OpenGirl","183, 68, 25","A","L$\t0","45\tsim","HUDs","Text","IM"])
       "modern status uses real optional values and compact roles"
 -- G1 (owner 12-13): "Add landmark here" is a bookmark ICON only (icon 10, no text) right after the region name.
 let fromRegion = dropWhile (\c -> case c of Kit KitStatusText _ _ 2 _ _ -> False; _ -> True) (modern measured)
 check (case fromRegion of
          (Kit KitStatusText _ "Nightfall Souls" 2 _ _ : Tooltip _ : Kit KitStatusButton 7015 "" 0 10 0
            : Tooltip "Add landmark here" : _) -> True
          _ -> False)
       "G1: the landmark-here bookmark is an icon-only button right after the region name, with its tooltip"
 check (length [() | (7015,_,_,_,_) <- mbuttons measured] == 1 && "LM+" `notElem` mtexts measured)
       "G1: one landmark-here control; the old LM+ text button is gone"
 check (null [() | (7015,_,_,_,_) <- mbuttons measured { statusRegion = "" }])
       "G1: no landmark-here control while the location is unknown"
 check ("16.7 ms per frame" `elem` [v|Tooltip v<-modern measured])
       "existing frame time remains available without a fifth stat column"
 check (null [() | (_,label,_,_,_) <- mbuttons measured,label=="OpenGirl"])
       "brand is a non-interactive label"
 check (all (`elem` actions (modern measured)) [7058,7059,7023,7012,7015,7016,7010,7013,7014])
       "menu, alerts, IM, music and location actions retain real existing IDs"
 check (all (\(_,label,_,_,_)->not(" on" `T.isSuffixOf` label||" off" `T.isSuffixOf` label)) (mbuttons measured))
       "toggle state uses dot/fill, never on/off label suffixes"
 check ([(on,icon)| (wid,_,on,icon,_)<-mbuttons measured,wid==7017]==[(1,0)]
        && [(on,icon)| (wid,_,on,icon,_)<-mbuttons measured{statusHudsHidden=True},wid==7017]==[(0,0)])
       "HUD visibility controls actual active dot/fill"
 check ([wid | (wid,_,_,_,_) <- mbuttons measured{statusGetUp=Just True}, wid==7019 || wid==7017] == [7019,7017]
        && null [() | (7019,_,_,_,_) <- mbuttons measured{statusGetUp=Just False}]
        && null [() | (7019,_,_,_,_) <- mbuttons measured])
       "Get up (7019) shows only when seated or animation was granted, before HUDs"
 check (null [()|Kit KitStatusText _ _ role _ _<-modern empty,role==4||role==5])
       "unknown balance/maturity have no placeholder"
 check (not ("0\tsim" `elem` mtexts empty{statusSimFps=Just 0}))
       "nonpositive default sim timing is omitted"
 check (statusCoordinates (Just(0/0,1,2))==Nothing && statusMaturityTag(Just 0)==Nothing)
       "invalid location measurements are omitted"
 check ("L$\t-5" `elem` mtexts measured{statusBalance=Just (-5)}) "real signed balance is not an unknown count"
 let utc y m d seconds=UTCTime(fromGregorian y m d) seconds
 check (statusSLT(utc 2026 3 8 (9*3600+59*60))=="01:59 SLT"
        &&statusSLT(utc 2026 3 8 (10*3600))=="03:00 SLT"
        &&statusSLT(utc 2026 11 1 (8*3600+59*60))=="01:59 SLT"
        &&statusSLT(utc 2026 11 1 (9*3600))=="01:00 SLT")
       "SLT switches at both Pacific DST boundaries"
 let directives = [(round role :: Int, gap) | Kit KitStatusSeparator _ _ role gap _ <- modern measured, role > 0]
 check (directives == [(1,14),(2,0),(3,0),(1,3),(2,0)])
       "financial/DD groups and flex spacer are explicit balanced layout directives"
 -- K2b: a first-use placement waits for the published work-area top, bounded. deferred = builds already deferred.
 let firstReady tops = length (takeWhile not (zipWith workTopPlacementReady tops [0 ..]))
 check (workTopDeferLimit == 5 && firstReady (repeat 0) == 5)
       "top pinned at 0 still places, at UI build 5 (never deferred forever)"
 check (firstReady (repeat 35) == 0 && firstReady (0 : repeat 35) == 1 && firstReady (repeat (0 / 0)) == 5)
       "a published top places at once; a NaN top counts as unpublished and is bounded too"
 putStrLn "PASS status: legacy295 wire compatibility, modern comp roles/actions/unknowns, measured-zero balance, Pacific DST, viewport reserve, bounded work-top deferral"
