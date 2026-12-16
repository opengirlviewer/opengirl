{-# LANGUAGE OverloadedStrings #-}
-- Owner-selected C layout for the existing On Air DJ tab.
-- All retained application state is here/in the worker client, not C++ widgets.
module Viewer.GUI.Broadcast
  ( BroadcastUI(..), newBroadcastUI, renderBroadcast, renderBroadcastBadge
  , handleBroadcastEvent, toggleBroadcastPanel, broadcastHotkey, broadcastVisibleNow
  ) where
import qualified Audio.Broadcast.Client as C
import qualified Audio.Broadcast.Config as Config
import Audio.Broadcast.Protocol
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.ParcelMusicTap as PM
import LLCommon.LLSD (LLSD(..))
import Viewer.UITypes
import Viewer.UIFFI (getInputBuf,setInputBuf)
import Renderer.FFI (rendererBroadcastUIVersion,rendererBroadcastStateVisible)
import Control.Monad (when,unless,void)
import Data.IORef
import Data.Word (Word32)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.List (findIndex)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

data BroadcastUI = BroadcastUI
  { bcClient :: !C.Client, bcSource :: !(IORef Source), bcMix :: !(IORef Mix)
  , bcProfile :: !(IORef Profile), bcProfileIndex :: !(IORef Int)
  , bcPassword :: !(IORef T.Text), bcInitialized :: !(IORef Bool)
  , bcSelectTab :: !(IORef Bool), bcTitle :: !(IORef T.Text)
  , bcNote :: !(IORef T.Text), bcSections :: !(IORef (Bool,Bool,Bool)), bcEditingProfile :: !(IORef Bool)
  , bcDjActive :: !(IORef Bool), bcAvailable :: !(IORef Bool)
  , bcQuietNav :: !(IORef Bool) -- one-shot: a hotkey/mouse toggle shows no focus ring
  , bcTitleSent :: !(IORef (Int,T.Text)) -- (session, title) of the last Update title; there is no other current title
  }
newBroadcastUI :: IO BroadcastUI
newBroadcastUI = do
  client <- C.newClient
  view <- C.readView client
  let profile=case C.profiles view of p:_ -> p; [] -> defaultProfile
  BroadcastUI client <$> newIORef (Source "System" "") <*> newIORef defaultMix
    <*> newIORef profile <*> newIORef 0 <*> newIORef "" <*> newIORef False
    <*> newIORef False <*> newIORef "" <*> newIORef "" <*> newIORef (True,True,False) <*> newIORef (T.null (profileHost profile))
    <*> newIORef False <*> newIORef False <*> newIORef False <*> newIORef (-1,"")
-- Reserved 35500..35699 in WidgetIds; no overlap with the existing Listener IDs.
wid :: Int -> Word32
wid n=fromIntegral (W.broadcastBase+n)
text :: T.Text -> [UICmd]
text t=[UIText t]   -- whole: cmdsToRaws carries > 127 B as head + CONT
small :: T.Text -> [UICmd]
-- Kit commands have no CONT path: a Kit label is cut at 127 B, so Kit prose stays chunked rows.
small t=map (\s -> Kit KitText 0 s 0 0 0) (chunkForUI t)
button :: Bool -> Int -> T.Text -> [UICmd]
button enabled n label
  | enabled=[ButtonWrap (wid n) label]
  | otherwise=[Kit KitDisabledButton (wid n) label 0 0 0]
combo :: Int -> T.Text -> Int -> [T.Text] -> [UICmd]
combo n label selected choices =
  [ComboBegin (wid n) label selected]
  ++ [ComboItem (wid n) value i (i==selected) | (i,value)<-zip [0..] choices] ++ [ComboEnd]
-- Plain device names; only a repeated name gets " #2", " #3" (display only:
-- selection stays by list index -> endpointId).
endpointLabels :: [Endpoint] -> [T.Text]
endpointLabels ds=zipWith label [0..] ds
  where label i d=let n=length (filter ((==name d).name) (take i ds))
                  in if n==0 then name d else name d<>" #"<>T.pack (show (n+1))
onOff :: Bool -> T.Text
onOff b=if b then "on" else "off"
orNone :: T.Text -> T.Text -> T.Text
orNone none t=if T.null t then none else t
section :: Int -> T.Text -> Bool -> [UICmd]
section n label open=[Kit KitBroadcastSection (wid n) label (if open then 1 else 0) 0 0]
profileFields :: [(Int,T.Text)]
profileFields=[(40,"Profile name"),(41,"Source host"),(42,"Port"),(43,"Mount"),(44,"Username"),(45,"Public listener URL")]
syncProfile :: BroadcastUI -> Profile -> IO ()
syncProfile ui p = do
  writeIORef (bcProfile ui) p
  writeIORef (bcPassword ui) ""
  writeIORef (bcNote ui) ""
  mapM_ (\(n,t) -> setInputBuf (wid n) (T.unpack t))
    [(40,profileName p),(41,profileHost p),(42,T.pack (show (profilePort p)))
    ,(43,profileMount p),(44,profileUser p),(45,profileListenerURL p),(46,"")]
initialise :: BroadcastUI -> IO Bool
initialise ui = do
  done <- readIORef (bcInitialized ui)
  unless done $ do
    version <- rendererBroadcastUIVersion
    if version/=5 then writeIORef (bcNote ui) "DJ engine update required. Rebuild and launch with the matching engine."
    else do
      readIORef (bcProfile ui) >>= syncProfile ui
      C.refresh (bcClient ui)
      writeIORef (bcAvailable ui) True
    writeIORef (bcInitialized ui) True
  readIORef (bcAvailable ui)
renderBroadcast :: BroadcastUI -> Float -> Float -> IO [UICmd]
renderBroadcast ui scale available = do
  selected <- readIORef (bcDjActive ui)
  if not selected then pure [] else do
    compatible <- initialise ui
    if not compatible then text <$> readIORef (bcNote ui)
      else renderBroadcastBody ui scale available
renderBroadcastBody :: BroadcastUI -> Float -> Float -> IO [UICmd]
renderBroadcastBody ui scale _available = do
  view <- C.readView (bcClient ui)
  source <- readIORef (bcSource ui)
  mix <- readIORef (bcMix ui)
  p <- readIORef (bcProfile ui)
  selectedProfile <- readIORef (bcProfileIndex ui)
  password <- readIORef (bcPassword ui)
  note <- readIORef (bcNote ui)
  (sourceOpen,destinationOpen,shortcutOpen) <- readIORef (bcSections ui)
  editingProfile <- readIORef (bcEditingProfile ui)
  title <- readIORef (bcTitle ui)
  sent <- readIORef (bcTitleSent ui)
  parcel <- PM.parcelMusicView
  let s=C.snapshot view; busy=active s; destinationLocked=busy && phaseName s/="Preview"
      list=[d | d<-C.endpoints view,kind d==if sourceKind source=="System" then "render" else "capture"]
      selected=fromMaybe (-1) (findIndex ((==sourceId source).endpointId) list)
      reason
        | "DJ worker" `T.isPrefixOf` C.clientNote view = C.clientNote view
        | selected<0 = "Choose an available audio source to go live."
        | not (validMix mix) = "Choose the microphone and check the mix gains."
        | profileProtocol p/="Icecast" || profileTls p = "This profile needs an unavailable protocol. Create a plain Icecast profile to continue."
        | otherwise = case Config.destination Config.Icecast (profileHost p) (profilePort p) False (profileMount p) (profileUser p) password of
            Right _ -> ""
            Left Config.InvalidHost -> "Enter a source host (without a URL or password)."
            Left Config.InvalidPort -> "Enter a source port from 1 to 65535."
            Left Config.InvalidMount -> "Enter a mount path such as /live.mp3."
            Left Config.InvalidUsername -> "Enter the source username."
            Left Config.InvalidPassword -> "Enter the source password for this session."
            Left _ -> "Check the destination profile."
      ready=T.null reason
      parcelIdle=PM.pmvReady parcel && not (PM.pmvBusy parcel)
      live=phaseName s=="Live"
      failed=phaseName s=="Failed"
      -- Counts are reported only while Live (the client drops one older than 15 s).
      listeners
        | not live = "Listeners: --"
        | otherwise = maybe "Listeners: not reported" (\n -> "Listeners: "<>T.pack (show n)) (C.listenerCount view)
      -- Running time only while a stream runs (Live, Connecting); every other phase shows none.
      clock=phaseName s=="Live" || phaseName s=="Connecting"
      row label meter =
        [Kit KitLevelMeter 0 (label<>" L") (realToFrac (peakL meter)) (realToFrac (rmsL meter)) 1
        ,SameLine,Kit KitLevelMeter 0 "R" (realToFrac (peakR meter)) (realToFrac (rmsR meter)) 0]
      -- Reset peaks keeps one place; a clip warning follows it (next line when it does not fit, never split).
      clipText=T.intercalate "  " (["INPUT CLIP" | clipped (inputMeter s)]++["MIX CLIP" | clipped (mixMeter s)])
      clipLine=if T.null clipText then [] else [Kit KitBroadcastState 0 clipText 2 1 0]
      -- Update title sends the field; the same title twice in one session sends nothing new.
      sentNow=fst sent==sessionId s && not (T.null (snd sent))
      titleReady=live && not (T.null (T.strip title)) && not (sentNow && snd sent==title)
      titleLine
        | sentNow = small ("Sent: "<>snd sent<>" ("<>(if T.null (C.titleStatus view) then "waiting for the server" else C.titleStatus view)<>")")
        | otherwise = if T.null (C.titleStatus view) then [] else small (C.titleStatus view)
  pure $
    [Kit KitBroadcastBegin 0 "" scale 0 0]
    ++ button ((not busy || phaseName s=="Preview") && ready) 0 "Go Live"
    ++ [SameLine] ++ button busy 1 "Stop"
    ++ [SameLine,Kit KitBroadcastState 0 (phaseLabel (phaseName s)) (if live then 1 else if phaseName s=="Uncertain" || phaseName s=="Failed" then 3 else 0) 0 0]
    ++ [Kit KitBroadcastMeta 0 ((if clock then "Time "<>elapsed (elapsedSeconds s)<>"   " else "")<>listeners) 0 0 0]
    -- End of the top row: the engine pins it, or the whole status block when that fits;
    -- the rest is ONE scroll region. The reason and next step come first in it.
    ++ [Kit KitBroadcastPin 0 "" 0 0 0]
    ++ (if not (T.null (fault s)) then [Kit KitBroadcastState 0 (fault s) 3 0 0] else [])
    -- Failed is not busy: Go Live stays the retry, and a greyed Go Live always says why.
    ++ (if failed then small "Check the server and your settings, then press Go Live to try again." else [])
    ++ (if not busy && not ready then small reason else [])
    ++ row "INPUT" (inputMeter s) ++ row "MIX" (mixMeter s)
    ++ small "Peak markers: maximum since reset" ++ [SameLine] ++ button busy 5 "Reset peaks" ++ clipLine
    ++ [Separator,Kit KitBroadcastSetupBegin 0 "" 0 0 0]
    ++ section 10 "Source and microphone" sourceOpen
    ++ (if sourceOpen then (if busy then text ("Source: "<>sourceKind source<>" (stop to change)")
        else combo 11 "Source type" (if sourceKind source=="System" then 1 else 0) ["Device","System"])
    ++ [Kit KitDisabledButton (wid 12) "App capture" 0 0 0]
    ++ small (if C.osBuild view==0 then "App capture unavailable; checking Windows version."
        else if C.osBuild view<20348
        then "App unavailable: requires Windows build 20348 or later."
        else "App capture is not implemented in this build.")
    ++ (if busy then small (case drop selected list of d:_ | selected>=0 -> name d; _ -> "Selected endpoint")
        else combo 13 "Endpoint" selected (endpointLabels list) ++ button True 14 "Refresh devices")
    ++ button (not busy && selected>=0 && validMix mix) 2 "Preview input"
    ++ small "Preview captures locally. It does not connect to a destination."
    ++ (if sourceKind source=="System"
        then small "System includes all audio on this output. Listening to your own stream here can feed it back into the broadcast."
        else [])
    ++ [SliderFloatDb (wid 15) "Source gain" (realToFrac (sourceGainDb mix)) (-60) 12]
    ++ (if busy then small (if micEnabled mix then "Microphone mixed (stop to change device)" else "Microphone off")
        else [Kit KitDisabledButton (wid 16) "Mic mix unavailable" 0 0 0]
             ++ small "Use a single device or system source in this build.")
    ++ (if micEnabled mix
        then [SliderFloatDb (wid 18) "Mic gain" (realToFrac (micGainDb mix)) (-60) 12
             ,Checkbox (wid 19) "Mute microphone" (micMuted mix)]
             ++ small "Source and microphone sample rates must match."
        else [])
    else [])
    ++ [Separator] ++ section 30 "Destination" destinationOpen
    ++ (if destinationOpen then
        (if destinationLocked || editingProfile then text ("Profile: "<>profileName p)
         else combo 31 "Profile" selectedProfile (map profileName (C.profiles view)))
    ++ (if destinationLocked then [] else
        if editingProfile then button True 33 "Save profile" ++ [SameLine] ++ button True 37 "Cancel"
        else button True 36 "Edit profile" ++ [SameLine]
             ++ button (length (C.profiles view)<32) 32 "New profile")
    ++ small "MP3 / 128 kbps. Device format is checked before streaming."
    ++ (if destinationLocked || not editingProfile then [] else
        concatMap (\(n,label) -> [UIText label,InputTextPersist (wid n) label 0]) profileFields
        ++ text ("Protocol: "<>profileProtocol p<>if profileTls p then " (requires TLS)" else "")
        ++ [Kit KitDisabledButton (wid 34) "SHOUTcast unavailable" 0 0 0
           ,Kit KitDisabledButton (wid 35) "HTTPS / TLS unavailable" 0 0 0]
        ++ small "Only plain Icecast is available. Existing TLS profiles are never downgraded automatically.")
    ++ (if destinationLocked then [] else
        [UIText "Source password (this session only)",InputPassword (wid 46) "Source password" 0]
        ++ small "Passwords are masked and never saved in destination profiles.")
    ++ [UIText "Title",InputTextPersist (wid 47) "Title" 0]
    ++ button titleReady 48 "Update title"
    ++ titleLine
    ++ text ("Listener URL: "<>profileListenerURL p)
    -- Parcel music: publishes the listener URL above (never the source login) to the land
    -- the agent stands on; the old music is saved first and the whole parcel is re-read after.
    ++ button (parcelIdle && not (T.null (T.strip (profileListenerURL p)))) 49 "Play my stream on this land"
    ++ [SameLine] ++ button (parcelIdle && PM.pmvCanRestore parcel) 50 "Put the old music back"
    ++ [SameLine] ++ button parcelIdle 51 "Check this land"
    -- The land's media Loop setting (written alone, the same checked write) + one media line.
    -- No rights check of ours: the sim decides; the hint only says when the land isn't ours.
    ++ (case PM.pmvLand parcel of
          Just lv ->
            (if parcelIdle then [Checkbox (wid 73) "Loop media on this land" (PM.lvMediaLoop lv)]
             else small ("Loop media on this land: " <> onOff (PM.lvMediaLoop lv)))
            ++ small ("Media on this land: "
                      <> (if PM.noMediaType (PM.lvMediaType lv) then "no media type" else PM.lvMediaType lv) <> ", "
                      <> orNone "no media URL" (PM.lvMediaURL lv) <> ", loop " <> onOff (PM.lvMediaLoop lv))
            ++ (if PM.lvOwnedByUs lv then [] else [ColorText PM.notOursHint 0.9 0.75 0.4])
          Nothing -> [])
    ++ small (if T.null (PM.pmvStatus parcel)
              then "Play sets this land's music to the listener URL (you need permission to change its music). The old music is saved first; Check only reads the land."
              else PM.pmvStatus parcel)
    else [])
    ++ [Separator] ++ section 60 "Panel shortcut" shortcutOpen
    ++ (if shortcutOpen then combo 61 "Show / hide DJ" (C.hotkey view) hotkeyChoices
    ++ small "A live broadcast keeps an indicator visible when this panel is hidden."
    else [])
    ++ (let footer=if T.null note then C.clientNote view else note
        in if not busy && not ready && footer==reason then [] else small footer)
    ++ [Kit KitBroadcastSetupEnd 0 "" 0 0 0,Kit KitBroadcastEnd 0 "" 0 0 0]
phaseLabel :: T.Text -> T.Text
phaseLabel phase=case phase of
  "Idle" -> "Off air"; "Failed" -> "FAILED"; "Live" -> "LIVE"
  "Uncertain" -> "Status unknown"; other -> other
elapsed :: Int -> T.Text
elapsed n =
  let two value=if value<10 then "0"++show value else show value
      seconds=max 0 n; minutes=div seconds 60
  in T.pack (if seconds>=3600 then show (div seconds 3600)++":"++two (mod minutes 60)++":"++two (mod seconds 60)
             else show minutes++":"++two (mod seconds 60))
broadcastVisibleNow :: BroadcastUI -> IO Bool
broadcastVisibleNow=C.mustShowBroadcast . bcClient
-- The badge is for a hidden panel. It yields only while THIS rebuild emits the DJ
-- body (panel open, DJ tab) AND the engine saw its phase label on screen last frame,
-- so a collapsed window, hidden dock tab, scrolled-away or covered label keeps it.
-- The cached command list is resubmitted between rebuilds, so the Haskell term makes
-- the badge appear in the same rebuild that drops the panel.
renderBroadcastBadge :: BroadcastUI -> Bool -> Float -> Float -> Float -> Float -> IO [UICmd]
renderBroadcastBadge ui panelOpen scale screenWidth screenHeight top = do
  v <- C.readView (bcClient ui)
  djTab <- readIORef (bcDjActive ui)
  shown <- if panelOpen && djTab then (/=0) <$> rendererBroadcastStateVisible else pure False
  -- Emitted with or without a badge, after the DJ panel's commands (both directions).
  quiet <- atomicModifyIORef' (bcQuietNav ui) (\x -> (False,x))
  let s=C.snapshot v; failed=phaseName s=="Failed"
      visible=broadcastVisible s && not (failed && C.failureAcknowledged v) && not shown
      quietNav=[Kit KitNavQuiet 0 "" 0 0 0 | quiet]
  -- The badge row never wraps (plain buttons): it sizes itself to its content, and a
  -- wrap test against its own last-frame width kept a narrow start a narrow column.
  if not visible then pure quietNav else
    pure $ quietNav ++ [Kit KitBroadcastBadgeBegin 0 "" scale 0 0
           ,FitWindowToContentAt screenWidth top screenWidth screenHeight,PanelSpec.panelWindowCommand "BroadcastBadge"
           ,Kit KitBroadcastState 0 (phaseLabel (phaseName s)<>(if failed || phaseName s=="Uncertain" then "" else " "<>elapsed (elapsedSeconds s))) (if phaseName s=="Live" then 1 else 3) 0 0
           ,SameLine,Button (wid 70) "DJ",SameLine]
        ++ [if failed then Button (wid 72) "Dismiss" else Button (wid 71) "Stop"]
        ++ (if (failed || phaseName s=="Uncertain") && not (T.null (fault s)) then [Kit KitBroadcastState 0 (T.take 120 (fault s)) 3 0 0] else [])
        ++ [EndWindow,Kit KitBroadcastBadgeEnd 0 "" 0 0 0]
toggleBroadcastPanel :: BroadcastUI -> IORef (Map.Map T.Text Bool) -> IO ()
toggleBroadcastPanel ui panels = do
  current <- readIORef (bcDjActive ui)
  open <- Map.findWithDefault False "DJ" <$> readIORef panels
  let hide=open && current
  modifyIORef' panels (Map.insert "DJ" (not hide))
  writeIORef (bcSelectTab ui) (not hide)
  writeIORef (bcQuietNav ui) True
  unless hide (writeIORef (bcDjActive ui) True)
broadcastHotkey :: BroadcastUI -> Int -> Bool -> Bool -> Bool -> IO Bool
broadcastHotkey ui key ctrl alt shift = do
  v <- C.readView (bcClient ui)
  pure (hotkeyMatches (C.hotkey v) key ctrl alt shift)

handleBroadcastEvent :: BroadcastUI -> IORef (Map.Map T.Text Bool) -> UIEvent -> IO ()
handleBroadcastEvent ui panels event = do
  v <- C.readView (bcClient ui)
  let busy=active (C.snapshot v); destinationLocked=busy && phaseName (C.snapshot v)/="Preview"; client=bcClient ui
      update f=do
        prior <- readIORef (bcMix ui)
        let requested=f prior
        accepted <- C.updateMix client requested
        when accepted (writeIORef (bcMix ui) requested)
      begin preview = unless (busy && (preview || phaseName (C.snapshot v)/="Preview")) $ do
        source <- readIORef (bcSource ui); mix <- readIORef (bcMix ui)
        p <- readIORef (bcProfile ui); secret <- readIORef (bcPassword ui)
        void (C.start client preview source mix p secret)
      profileEdit n = unless destinationLocked $ do
        value <- T.pack <$> getInputBuf (wid n)
        case n of
          46 -> writeIORef (bcPassword ui) value
          _ -> modifyIORef' (bcProfile ui) $ \p -> case n of
            40 -> p{profileName=value}; 41 -> p{profileHost=value}
            42 -> p{profilePort=fromMaybe 0 (readMaybe (T.unpack value))}
            43 -> p{profileMount=value}; 44 -> p{profileUser=value}
            45 -> p{profileListenerURL=value}; _ -> p
  case event of
    TabChanged id' _ | id'==9481 -> writeIORef (bcDjActive ui) False
                     | id'==9482 -> writeIORef (bcDjActive ui) True
    ButtonClicked id' | id'==wid 0 -> begin False
                      | id'==wid 1 || id'==wid 71 -> C.stop client
                      | id'==wid 72 -> C.dismissFailure client
                      | id'==wid 2 -> begin True
                      | id'==wid 5 -> C.resetClip client
                      | id'==wid 10 -> modifyIORef' (bcSections ui) (\(a,b,c)->(not a,b,c))
                      | id'==wid 30 -> modifyIORef' (bcSections ui) (\(a,b,c)->(a,not b,c))
                      | id'==wid 60 -> modifyIORef' (bcSections ui) (\(a,b,c)->(a,b,not c))
                      | id'==wid 48 -> do
                          t <- readIORef (bcTitle ui); prior <- readIORef (bcTitleSent ui)
                          let gen=sessionId (C.snapshot v)
                          unless (T.null (T.strip t) || prior==(gen,t)) $ do
                            writeIORef (bcTitleSent ui) (gen,t)
                            C.updateTitle client t
                      | id'==wid 49 -> do
                          p <- readIORef (bcProfile ui); secret <- readIORef (bcPassword ui)
                          PM.parcelMusicApply (profileListenerURL p) secret
                      | id'==wid 50 -> PM.parcelMusicRestore
                      | id'==wid 51 -> PM.parcelMusicCheck
                      | id'==wid 14 -> unless busy (C.refresh client)
                      | id'==wid 32 -> unless (destinationLocked || length (C.profiles v)>=32) $ do
                          syncProfile ui defaultProfile
                          writeIORef (bcProfileIndex ui) (length (C.profiles v))
                          writeIORef (bcEditingProfile ui) True
                      | id'==wid 33 -> unless destinationLocked $ do
                          p <- readIORef (bcProfile ui); i <- readIORef (bcProfileIndex ui)
                          let ps=C.profiles v; next=take i ps++[p]++drop (i+1) ps
                          if T.null (profileName p) then writeIORef (bcNote ui) "Enter a profile name."
                          else if profileProtocol p/="Icecast" || profileTls p
                            then writeIORef (bcNote ui) "Unsupported profile. Create a plain Icecast profile; no TLS downgrade is automatic."
                          else do
                            admitted <- C.saveProfiles client next (C.hotkey v)
                            when admitted $ do
                              writeIORef (bcEditingProfile ui) False
                              writeIORef (bcNote ui) ""
                      | id'==wid 36 -> unless destinationLocked (writeIORef (bcEditingProfile ui) True)
                      | id'==wid 37 -> unless destinationLocked $ do
                          i <- readIORef (bcProfileIndex ui)
                          case drop i (C.profiles v) of
                            p:_ | i>=0 -> syncProfile ui p
                            _ -> do
                              let fallback=case C.profiles v of first:_ -> first; [] -> defaultProfile
                              syncProfile ui fallback
                              writeIORef (bcProfileIndex ui) 0
                          writeIORef (bcEditingProfile ui) False
                      | id'==wid 70 -> do
                          modifyIORef' panels (Map.insert "DJ" True)
                          writeIORef (bcSelectTab ui) True
                          writeIORef (bcQuietNav ui) True
                          writeIORef (bcDjActive ui) True
    SliderChanged id' value | id'==wid 15 -> update (\m->m{sourceGainDb=realToFrac value})
                            | id'==wid 18 -> update (\m->m{micGainDb=realToFrac value})
    CheckboxToggled id' enabled | id'==wid 16 -> writeIORef (bcNote ui) "Microphone mixing is not available in this build."
                               | id'==wid 19 -> update (\m->m{micMuted=enabled})
                               | id'==wid 35 -> unless destinationLocked (modifyIORef' (bcProfile ui) (\p->p{profileTls=enabled}))
                               | id'==wid 73 -> PM.parcelMediaApply [("media_loop",LLSDInteger (if enabled then 1 else 0))]
    ComboSelected id' i | id'==wid 11 && not busy && elem i [0,1] ->
                            writeIORef (bcSource ui) (Source (if i==0 then "Device" else "System") "")
                        | id'==wid 13 && not busy -> do
                            source <- readIORef (bcSource ui)
                            let ds=filter (\d->kind d==if sourceKind source=="System" then "render" else "capture") (C.endpoints v)
                            case drop i ds of d:_ | i>=0 -> writeIORef (bcSource ui) source{sourceId=endpointId d}; _ -> pure ()
                        | id'==wid 17 && not busy ->
                            case drop i (filter ((=="capture").kind) (C.endpoints v)) of
                              d:_ | i>=0 -> modifyIORef' (bcMix ui) (\m->m{micEndpoint=endpointId d})
                              _ -> pure ()
                        | id'==wid 31 && not destinationLocked -> case drop i (C.profiles v) of
                            p:_ | i>=0 -> syncProfile ui p >> writeIORef (bcProfileIndex ui) i >> writeIORef (bcEditingProfile ui) False
                            _ -> pure ()
                        | id'==wid 34 && not destinationLocked -> modifyIORef' (bcProfile ui) (\p->p{profileProtocol=if i==0 then "Icecast" else "SHOUTcast"})
                        | id'==wid 61 -> C.setHotkey client i
    TextChanged id' | id'>=wid 40 && id'<=wid 46 -> profileEdit (fromIntegral id'-W.broadcastBase)
                    | id'==wid 47 -> T.pack <$> getInputBuf id' >>= writeIORef (bcTitle ui)
    _ -> pure ()
